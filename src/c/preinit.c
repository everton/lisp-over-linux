/* preinit: the real PID 1 entry point.
 *
 * Job: set up the minimal filesystem environment that SBCL needs, then
 * hand the process over to the Lisp supervisor via execv (the process keeps
 * PID 1 — execv replaces the program image, not the process).
 *
 * Why a C shim instead of doing this in Lisp?  An SBCL :executable image
 * locates its embedded core by reading /proc/self/exe, so /proc must already
 * be mounted *before* SBCL starts. The C preinit guarantees that ordering.
 *
 * Since storage landed (doc/storage.org) it does three more things, all of
 * them PRIVILEGED and all of them done once, here, while we are still root:
 *
 *   1. find the laptop's own disk and mount it PRIVATELY at /mnt/host
 *      (read-only), and bind-mount ONLY its /home onto our /home (read-write).
 *      Our / stays the tiny initramfs; the host's / is never our /.
 *   2. fork a tiny root helper, "lol-rootd", that keeps the few privileged
 *      jobs the Lisp cannot do as a user: chown hotplugged devices to the
 *      user, remount the disk read-only before power-off (SIGUSR1), and
 *      one request per real-time signal (40, 43 and 44 carry sigqueue's
 *      one-word payload): 40 set the clock, 41 copy the host's Wi-Fi
 *      profiles for the user, 42 install a new build into the host's
 *      /boot/lisp, 43 set the panel's brightness, 44 suspend to idle, 45
 *      check the user's password for the screen lock — the one request whose
 *      data does not fit in a word, so the password comes over a FIFO only
 *      the user can open.
 *   3. become the USER (e.g. everton, uid 1000) before exec'ing the Lisp,
 *      keeping only five named capabilities. Everything the environment
 *      creates on the real disk is then owned by the user — and it cannot
 *      write anywhere the user could not.
 *
 * Every step is non-fatal: no disk / no user means "run as root on the
 * initramfs alone", exactly the system as it was before storage (and what
 * QEMU without a disk image boots into).
 */
#define _GNU_SOURCE
#include <sys/mman.h>
#include <sys/mount.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/prctl.h>
#include <sys/syscall.h>
#include <sys/fsuid.h>
#include <sys/wait.h>
#include <dirent.h>
#include <stdint.h>
#include <errno.h>
#include <fcntl.h>
#include <grp.h>
#include <poll.h>
#include <sched.h>
#include <signal.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

/* Capability numbers and the capset(2) ABI, copied from the kernel's
 * include/uapi/linux/capability.h (musl ships no kernel headers). */
#define CAP_NET_BIND_SERVICE 10
#define CAP_NET_ADMIN        12
#define CAP_NET_RAW          13
#define CAP_SYS_BOOT         22
#define CAP_SYS_TTY_CONFIG   26
#define CAP_LAST_CAP         40   /* CAP_CHECKPOINT_RESTORE, as of 7.2 */
#define _LINUX_CAPABILITY_VERSION_3 0x20080522
struct __user_cap_header_struct { unsigned version; int pid; };
struct __user_cap_data_struct   { unsigned effective, permitted, inheritable; };

/* ---- small helpers ------------------------------------------------------ */

/* Everything we say goes into the KERNEL LOG via /dev/kmsg, so it is printed on
 * every console= (tty0 AND the serial line, where serial.log catches it) and
 * sits in dmesg next to the kernel's own lines — fd 2 alone reaches only the
 * last console= (tty0). "<6>" is the KERN_INFO priority prefix. */
static int kmsg_fd = -1;
static void say_line(const char *msg) {
    char line[600];
    int n = snprintf(line, sizeof line, "<6>preinit: %s\n", msg);
    /* Opened once, while still root, and kept: /dev/kmsg is root-only for
     * writing, and an fd already open stays usable after we become the user.
     * O_CLOEXEC so the Lisp does not inherit it. */
    if (kmsg_fd < 0) kmsg_fd = open("/dev/kmsg", O_WRONLY | O_CLOEXEC);
    if (kmsg_fd < 0 || write(kmsg_fd, line, (size_t)n) < 0) fputs(line + 3, stderr);
}
#define say(...) do { char m_[500]; snprintf(m_, sizeof m_, __VA_ARGS__); say_line(m_); } while (0)

static void msleep(long ms) {
    struct timespec ts = { ms / 1000, (ms % 1000) * 1000000L };
    nanosleep(&ts, NULL);
}

/* Read a whole small file into BUF (NUL-terminated). Returns length or -1. */
static int slurp(const char *path, char *buf, size_t size) {
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd < 0) return -1;
    ssize_t n = read(fd, buf, size - 1);
    close(fd);
    if (n < 0) return -1;
    buf[n] = 0;
    return (int)n;
}

/* ---- configuration: /etc/lol.conf, overridden by the kernel cmdline ----- */
/*
 * build.sh writes /etc/lol.conf into the initramfs from the BUILD host, which
 * is the laptop the image boots on:  user=everton  disk=UUID=<fs of $HOME>.
 * Any `lol.user=` / `lol.disk=` on the kernel command line wins, so a GRUB
 * entry (or a different machine) can say otherwise without a rebuild.
 * lol.disk=none disables storage entirely.
 */
static char cfg_user[64] = "";
static char cfg_disk[128] = "";

static void set_key(const char *key, const char *val) {
    if (!strcmp(key, "user")) snprintf(cfg_user, sizeof cfg_user, "%s", val);
    if (!strcmp(key, "disk")) snprintf(cfg_disk, sizeof cfg_disk, "%s", val);
}

static void read_config(void) {
    char buf[4096], *line, *save;
    if (slurp("/etc/lol.conf", buf, sizeof buf) > 0)
        for (line = strtok_r(buf, "\n", &save); line; line = strtok_r(NULL, "\n", &save)) {
            char *eq = strchr(line, '=');
            if (line[0] == '#' || !eq) continue;
            *eq = 0;
            set_key(line, eq + 1);
        }
    /* /proc/cmdline is one line of space-separated words. */
    if (slurp("/proc/cmdline", buf, sizeof buf) > 0)
        for (line = strtok_r(buf, " \n", &save); line; line = strtok_r(NULL, " \n", &save)) {
            char *eq = strchr(line, '=');
            if (strncmp(line, "lol.", 4) || !eq) continue;
            *eq = 0;
            set_key(line + 4, eq + 1);
        }
    /* QEMU cannot pass a cmdline to an EFISTUB kernel booted from OVMF (ours is
     * built in), but it CAN hand the guest named blobs through its fw_cfg device:
     * -fw_cfg name=opt/lol/disk,string=9p:hostroot shows up, with
     * CONFIG_FW_CFG_SYSFS (tag #26), as a file under /sys/firmware/qemu_fw_cfg.
     * Real hardware has no fw_cfg, so these are test-only switches by construction. */
    {
        static const char *keys[] = { "user", "disk" };
        for (unsigned i = 0; i < sizeof keys / sizeof *keys; i++) {
            char path[128];
            snprintf(path, sizeof path, "/sys/firmware/qemu_fw_cfg/by_name/opt/lol/%s/raw", keys[i]);
            int n = slurp(path, buf, sizeof buf);
            if (n > 0) { buf[strcspn(buf, "\n")] = 0; set_key(keys[i], buf); }
        }
    }
}

/* ---- finding the disk: read ext4 superblocks ourselves ------------------ */
/*
 * There is no udev and no blkid here, so "UUID=..." has nobody to resolve it.
 * We do what blkid does for ext2/3/4: the superblock sits 1024 bytes into the
 * partition; at +0x38 is the magic 0xEF53 (little-endian), at +0x68 the
 * 16-byte UUID and at +0x78 the 16-byte volume label. /sys/class/block lists
 * every block device the kernel found (disks AND partitions), and devtmpfs
 * has made /dev/<name> for each.
 */
struct ext_id { int ok; char uuid[37]; char label[17]; };

static struct ext_id read_ext_id(const char *dev) {
    struct ext_id id = { 0 };
    unsigned char sb[256];
    int fd = open(dev, O_RDONLY | O_CLOEXEC);
    if (fd < 0) return id;
    if (pread(fd, sb, sizeof sb, 1024) == (ssize_t)sizeof sb &&
        sb[0x38] == 0x53 && sb[0x39] == 0xEF) {
        const unsigned char *u = sb + 0x68;
        snprintf(id.uuid, sizeof id.uuid,
                 "%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x",
                 u[0], u[1], u[2], u[3], u[4], u[5], u[6], u[7],
                 u[8], u[9], u[10], u[11], u[12], u[13], u[14], u[15]);
        memcpy(id.label, sb + 0x78, 16);
        id.ok = 1;
    }
    close(fd);
    return id;
}

/* Is there a controller whose disk we could be waiting for? Read each PCI
 * device's class/vendor/device from sysfs: class 0x010802 is "mass storage /
 * non-volatile memory / NVMe"; vendor 0x1af4 device 0x1001 or 0x1042 is a
 * virtio-blk disk (legacy / modern). Without one there is nothing to wait for —
 * a diskless QEMU boot must not stall. (QEMU's q35 always has an AHCI
 * controller, class 0x0106, which we have no driver for: deliberately ignored.) */
static int storage_controller_present(void) {
    DIR *d = opendir("/sys/bus/pci/devices");
    struct dirent *e;
    int found = 0;
    while (d && !found && (e = readdir(d))) {
        char p[300], v[32];
        if (e->d_name[0] == '.') continue;
        snprintf(p, sizeof p, "/sys/bus/pci/devices/%s/class", e->d_name);
        if (slurp(p, v, sizeof v) > 0 && !strncmp(v, "0x010802", 8)) found = 1;
        snprintf(p, sizeof p, "/sys/bus/pci/devices/%s/vendor", e->d_name);
        if (slurp(p, v, sizeof v) > 0 && !strncmp(v, "0x1af4", 6)) {
            snprintf(p, sizeof p, "/sys/bus/pci/devices/%s/device", e->d_name);
            if (slurp(p, v, sizeof v) > 0 && (!strncmp(v, "0x1001", 6) || !strncmp(v, "0x1042", 6)))
                found = 1;
        }
    }
    if (d) closedir(d);
    return found;
}

/* Resolve cfg_disk (UUID=…, LABEL=…, or a /dev path) to a device path in OUT.
 * NVMe and USB controllers probe asynchronously, so the partition may not
 * exist yet when we get here: retry for up to ~8 seconds — but only if a
 * controller that could carry it exists at all. */
static int find_disk(char *out, size_t size) {
    int attempts = storage_controller_present() ? 40 : 1;
    for (int attempt = 0; attempt < attempts; attempt++) {
        if (cfg_disk[0] == '/') {
            if (access(cfg_disk, F_OK) == 0) { snprintf(out, size, "%s", cfg_disk); return 1; }
        } else {
            DIR *d = opendir("/sys/class/block");
            struct dirent *e;
            while (d && (e = readdir(d))) {
                if (e->d_name[0] == '.') continue;
                char dev[300];
                snprintf(dev, sizeof dev, "/dev/%s", e->d_name);
                struct ext_id id = read_ext_id(dev);
                if (!id.ok) continue;
                if ((!strncmp(cfg_disk, "UUID=", 5) && !strcasecmp(cfg_disk + 5, id.uuid)) ||
                    (!strncmp(cfg_disk, "LABEL=", 6) && !strcmp(cfg_disk + 6, id.label))) {
                    snprintf(out, size, "%s", dev);
                    closedir(d);
                    return 1;
                }
            }
            if (d) closedir(d);
        }
        msleep(200);
    }
    return 0;
}

/* ---- QEMU only: the build host's REAL root over 9p ---------------------- */
/*
 * test-disk.img (make-test-disk.sh) has a passwd and a /home but no Debian, so
 * anything that runs the host's programs — a container (doc/containers.org),
 * Chrome (doc/web-browser.org), wpa_supplicant — cannot be tried against it.
 * For those, QEMU shares the build host's whole / READ-ONLY with
 *   -virtfs local,path=/,mount_tag=hostroot,security_model=none,readonly=on
 *   -fw_cfg name=opt/lol/disk,string=9p:hostroot
 * and we mount it where the laptop's disk would go. virtio-9p is a file-sharing
 * protocol over a virtio queue (CONFIG_NET_9P_VIRTIO + CONFIG_9P_FS, tag #26).
 * The host's /home must not be written from a test, so /home becomes an
 * OVERLAY: the host's /home as the read-only lower layer, a tmpfs as the upper
 * one that takes every write and vanishes at power-off. If overlay refuses the
 * 9p lower layer, an empty tmpfs /home is the fallback.
 */
static int mount_storage_9p(const char *tag) {
    mkdir("/mnt", 0755);
    mkdir("/mnt/host", 0755);
    if (mount(tag, "/mnt/host", "9p", MS_RDONLY | MS_NOSUID | MS_NODEV,
              "trans=virtio,version=9p2000.L,access=any,cache=loose,msize=262144") != 0) {
        say("storage: 9p mount of tag '%s' failed: %s", tag, strerror(errno));
        return 0;
    }
    mkdir("/run", 0755);
    mount("tmpfs", "/run", "tmpfs", 0, "size=256m,mode=0755");
    mkdir("/run/home-upper", 0755);
    mkdir("/run/home-work", 0755);
    if (mount("overlay", "/home", "overlay", 0,
              "lowerdir=/mnt/host/home,upperdir=/run/home-upper,workdir=/run/home-work") == 0)
        say("storage: 9p '%s' -> /mnt/host (ro); /home = host /home + tmpfs overlay", tag);
    else {
        say("storage: overlay on /home failed (%s) — empty tmpfs /home instead", strerror(errno));
        mount("tmpfs", "/home", "tmpfs", 0, "size=256m,mode=0755");
    }
    return 1;
}

/* ---- mounting: the host's / stays apart; only /home is shared ----------- */
static int mount_storage(void) {
    char dev[300];
    if (!cfg_disk[0] || !strcmp(cfg_disk, "none")) { say("storage: off (no disk configured)"); return 0; }
    if (!strncmp(cfg_disk, "9p:", 3)) return mount_storage_9p(cfg_disk + 3);
    if (!find_disk(dev, sizeof dev)) { say("storage: %s not found — running without a disk", cfg_disk); return 0; }

    mkdir("/mnt", 0755);
    mkdir("/mnt/host", 0755);
    /* nosuid+nodev: nothing on the host disk can become root here or be a
     * device node we honour. The filesystem itself is mounted read-WRITE —
     * the superblock has one rw/ro state, and /home needs to write. */
    if (mount(dev, "/mnt/host", "ext4", MS_NOSUID | MS_NODEV, NULL) != 0) {
        say("storage: mount %s on /mnt/host failed: %s", dev, strerror(errno));
        return 0;
    }
    /* A BIND mount makes the same directory appear in a second place. Only the
     * host's /home crosses over into our tree. */
    if (mount("/mnt/host/home", "/home", NULL, MS_BIND, NULL) != 0)
        say("storage: bind /home failed: %s", strerror(errno));
    /* Then make the /mnt/host VIEW read-only. A bind-remount changes the flags
     * of one mount point, not of the filesystem, so /home stays writable while
     * the host's /etc, /usr … can be read (fonts, pictures, docs) but never
     * written from here — even before we stop being root. */
    if (mount(NULL, "/mnt/host", NULL, MS_REMOUNT | MS_BIND | MS_RDONLY | MS_NOSUID | MS_NODEV, NULL) != 0)
        say("storage: read-only remount of /mnt/host failed: %s", strerror(errno));
    say("storage: %s (%s) -> /mnt/host (ro), /mnt/host/home -> /home (rw)", dev, cfg_disk);
    return 1;
}

/* ---- the user: looked up in the HOST's /etc/passwd ---------------------- */
/*
 * Our initramfs has no /etc/passwd (nobody logs in to it). The uid that owns
 * the user's files is whatever the host says it is, so we read the host's
 * passwd/group through /mnt/host. passwd lines: name:x:uid:gid:gecos:home:shell
 */
struct user { int ok; uid_t uid; gid_t gid; char home[256]; gid_t groups[64]; int ngroups; };

static struct user lookup_user(const char *name) {
    struct user u = { 0 };
    static char buf[1 << 16];
    char *line, *save;
    if (!name[0] || slurp("/mnt/host/etc/passwd", buf, sizeof buf) <= 0) return u;
    for (line = strtok_r(buf, "\n", &save); line; line = strtok_r(NULL, "\n", &save)) {
        char *f[7] = { 0 }; int n = 0;
        for (char *p = line; n < 7; n++) { f[n] = p; p = strchr(p, ':'); if (!p) { n++; break; } *p++ = 0; }
        if (n >= 6 && !strcmp(f[0], name)) {
            u.uid = (uid_t)atoi(f[2]); u.gid = (gid_t)atoi(f[3]);
            snprintf(u.home, sizeof u.home, "%s", f[5]);
            u.ok = 1;
            break;
        }
    }
    if (!u.ok) return u;
    /* Supplementary groups: group lines are name:x:gid:member,member,… */
    u.groups[u.ngroups++] = u.gid;
    if (slurp("/mnt/host/etc/group", buf, sizeof buf) > 0)
        for (line = strtok_r(buf, "\n", &save); line && u.ngroups < 64; line = strtok_r(NULL, "\n", &save)) {
            char *c1 = strchr(line, ':'), *c2 = c1 ? strchr(c1 + 1, ':') : NULL, *c3 = c2 ? strchr(c2 + 1, ':') : NULL;
            if (!c3) continue;
            gid_t g = (gid_t)atoi(c2 + 1);
            for (char *m = strtok(c3 + 1, ","); m; m = strtok(NULL, ","))
                if (!strcmp(m, name) && g != u.gid) { u.groups[u.ngroups++] = g; break; }
        }
    return u;
}

/* ---- devices: the user must be able to open what the Lisp opens --------- */
/*
 * devtmpfs creates nodes root-owned (fb0 0600, input/event* 0600 …). The Lisp
 * opens /dev/fb0 and /dev/tty0 read-write and /dev/input/event* read-only, so
 * hand those to the user. Run once now, then again by lol-rootd whenever a
 * device appears later (a USB mouse plugged in after boot).
 */
static void chown_dir_matching(const char *dir, const char *prefix, uid_t uid, gid_t gid) {
    DIR *d = opendir(dir);
    struct dirent *e;
    while (d && (e = readdir(d))) {
        if (strncmp(e->d_name, prefix, strlen(prefix))) continue;
        char p[300]; struct stat st;
        snprintf(p, sizeof p, "%s/%s", dir, e->d_name);
        if (lstat(p, &st) == 0 && (S_ISCHR(st.st_mode)) && st.st_uid != uid)
            chown(p, uid, gid);
    }
    if (d) closedir(d);
}

static void give_devices(uid_t uid, gid_t gid) {
    chown_dir_matching("/dev", "fb", uid, gid);
    chown_dir_matching("/dev", "tty", uid, gid);   /* tty, tty0, tty1 … (not ttyS*: harmless too) */
    chown_dir_matching("/dev/input", "event", uid, gid);
    /* Wi-Fi's soft kill switch (file:../../doc/networking.org::#wi-fi): writing an rfkill_event to
     * /dev/rfkill unblocks the radio, and the kernel checks nothing but the file's
     * permission (net/rfkill/core.c, rfkill_fop_write) — so the user owning the
     * node is all it takes. (The sysfs `soft' file would also want CAP_NET_ADMIN.) */
    chown_dir_matching("/dev", "rfkill", uid, gid);
    /* Sound (tag #29, file:../../doc/screencast.org::#userland-card-device-nodes): controlC0 (the mixer and the jacks),
     * pcmC0D0p / pcmC0D0c (play / record), timer. The host's ffmpeg and mplayer open
     * them from the container, which bind-mounts our /dev. "" matches every name;
     * the S_ISCHR test above skips the by-path/ directory. */
    chown_dir_matching("/dev/snd", "", uid, gid);
    /* The camera (tag #32, file:../../doc/web-browser.org::#video-calls-google-meet): the webcam's V4L2 nodes
     * (video0 the picture, video1 its metadata). The host's Chrome opens them from
     * the web container, which bind-mounts our /dev, for a call's getUserMedia. */
    chown_dir_matching("/dev", "video", uid, gid);
}

/* /etc/resolv.conf (file:../../doc/networking.org::#userland-half-reaching-network). The Lisp rewrites it from every DHCP
 * lease (dns.lisp, WRITE-RESOLV-CONF) so glibc programs — the host's tools run in
 * a container — resolve through the same servers. Our /etc is root's, and the user
 * gets no write permission on it; instead we create this ONE file now and give it
 * to the user. Created in every boot, so a root-run (diskless) Lisp finds it too. */
static void give_resolv_conf(uid_t uid, gid_t gid, int to_user) {
    int fd = open("/etc/resolv.conf", O_WRONLY | O_CREAT | O_CLOEXEC, 0644);
    if (fd < 0) { say("resolv.conf: %s", strerror(errno)); return; }
    if (to_user && fchown(fd, uid, gid) != 0) say("resolv.conf: chown: %s", strerror(errno));
    close(fd);
}

/* ---- /etc/hosts: ours, then the host's -------------------------------------- */
/*
 * The image ships a two-line /etc/hosts (localhost, lol). The names you gave your
 * own machines live in the HOST's /etc/hosts, so append that, once, at boot: our
 * resolver (dns.lisp) reads /etc/hosts before it asks DNS, and every container
 * gets this same file bound over its own (lol-ct.c, etc_file) — so a terminal in a
 * container resolves the same names as Debian does. Read at BOOT, not baked in at
 * build time, so an edit in Debian needs no rebuild (the rule in AGENTS.md: host
 * files are used at runtime, from /mnt/host). Root-only: /etc is ours, not the
 * user's. Duplicates (localhost twice) are harmless: the first match wins.
 */
static void merge_host_hosts(void) {
    static char buf[64 * 1024];
    int n = slurp("/mnt/host/etc/hosts", buf, sizeof buf);
    if (n <= 0) return;
    int fd = open("/etc/hosts", O_WRONLY | O_APPEND | O_CLOEXEC);
    if (fd < 0) { say("hosts: %s", strerror(errno)); return; }
    static const char hdr[] = "\n# ---- appended at boot from the host's /etc/hosts (preinit.c) ----\n";
    if (write(fd, hdr, sizeof hdr - 1) < 0 || write(fd, buf, n) < 0)
        say("hosts: write: %s", strerror(errno));
    else
        say("hosts: appended the host's /etc/hosts (%d bytes)", n);
    close(fd);
}

/* ---- lol-rootd: the one process that stays root ------------------------- */
/*
 * Privilege separation in miniature. The Lisp runs as the user; this child of
 * ours keeps root for these two jobs (and the two requests below them):
 *   - every second, give newly appeared device nodes to the user (a poor
 *     man's udev: polling is ~nothing at this scale and needs no netlink);
 *   - on SIGUSR1 (sent by the Lisp's power-off), sync and remount the disk
 *     read-only, so the host finds a clean filesystem next boot. A user
 *     cannot unmount (that needs CAP_SYS_ADMIN, which is nearly root).
 * The Lisp finds it through $LOL_ROOTD_PID.
 */
static volatile sig_atomic_t want_shutdown = 0;
static void on_usr1(int sig) { (void)sig; want_shutdown = 1; }

/* ---- two more requests, each one signal (file:../../doc/networking.org::#userland-half-reaching-network file:../../doc/networking.org::#wi-fi) ------ */
/*
 * A request to lol-rootd is a SIGNAL, never a message to parse: the whole
 * vocabulary is a handful of signal numbers, so there is nothing for a confused or
 * hostile Lisp to smuggle in. The numbers are fixed here and in the Lisp (not
 * SIGRTMIN+n, which glibc and musl number differently: 34 vs 35).
 *
 *   ROOTD_SIG_SETTIME (40)  set the clock. Queued with sigqueue(2), whose
 *       one-word payload (si_value) carries the new time as UNIX MILLISECONDS.
 *       Setting the clock needs CAP_SYS_TIME, which PID 1 deliberately lacks;
 *       sntp.lisp asks the network what time it is and sends us the answer.
 *       We refuse anything before 2026-01-01: a clock set to 1970 would make
 *       every TLS certificate "not yet valid", the very thing this is for.
 *   ROOTD_SIG_NMIMPORT (41) copy the host's NetworkManager Wi-Fi profiles
 *       (the .nmconnection files in /mnt/host/etc/NetworkManager/system-
 *       connections — root only, 0600, they hold the passphrases) to
 *       /tmp/lol-nm-import/, so
 *       wifi.lisp can join a network the laptop already knows. Read as root,
 *       WRITTEN AS THE USER: setfsuid(2) switches the identity the kernel
 *       checks for file access only, so whatever /tmp/lol-nm-import turns out
 *       to be (a symlink the user planted, say) we can write nothing there the
 *       user could not. /tmp is a tmpfs: the copies vanish at power-off.
 */
#define ROOTD_SIG_SETTIME  40
#define ROOTD_SIG_NMIMPORT 41
#define EARLIEST_SANE_TIME 1767225600LL     /* 2026-01-01T00:00:00Z */
static volatile sig_atomic_t want_settime = 0, want_nmimport = 0;
static volatile long long settime_ms = 0;
static uid_t rootd_uid;

static void on_settime(int sig, siginfo_t *si, void *ctx) {
    (void)sig; (void)ctx;
    /* Only the user's processes (or root) can signal us at all — kill(2)'s rule
     * — but say so explicitly: si_uid is the SENDER's real uid. */
    if (si->si_code == SI_QUEUE && (si->si_uid == rootd_uid || si->si_uid == 0)) {
        settime_ms = (long long)(intptr_t)si->si_value.sival_ptr;
        want_settime = 1;
    }
}
static void on_nmimport(int sig) { (void)sig; want_nmimport = 1; }

static void do_settime(void) {
    long long ms = settime_ms;
    if (ms / 1000 < EARLIEST_SANE_TIME) { say("lol-rootd: refused clock %lld ms (before 2026)", ms); return; }
    struct timespec ts = { (time_t)(ms / 1000), (long)(ms % 1000) * 1000000L };
    if (clock_settime(CLOCK_REALTIME, &ts) != 0) say("lol-rootd: clock_settime: %s", strerror(errno));
    else say("lol-rootd: clock set to %lld (unix seconds)", ms / 1000);
}

static void do_nmimport(uid_t uid, gid_t gid) {
    static const char *src = "/mnt/host/etc/NetworkManager/system-connections";
    static const char *dst = "/tmp/lol-nm-import";
    DIR *d = opendir(src);
    struct dirent *e;
    int n = 0;
    if (!d) { say("lol-rootd: nm import: %s: %s", src, strerror(errno)); return; }
    setfsgid(gid); setfsuid(uid);               /* from here on, file access as the user */
    mkdir(dst, 0700);
    setfsuid(0); setfsgid(0);
    while ((e = readdir(d))) {
        size_t len = strlen(e->d_name);
        if (len < 14 || strcmp(e->d_name + len - 13, ".nmconnection")) continue;
        char from[600], to[600], buf[16384];
        snprintf(from, sizeof from, "%s/%s", src, e->d_name);
        int sz = slurp(from, buf, sizeof buf);  /* as root: the source is 0600 root */
        if (sz <= 0) continue;
        snprintf(to, sizeof to, "%s/%s", dst, e->d_name);
        setfsgid(gid); setfsuid(uid);
        int fd = open(to, O_WRONLY | O_CREAT | O_TRUNC | O_NOFOLLOW | O_CLOEXEC, 0600);
        if (fd >= 0) { if (write(fd, buf, (size_t)sz) == sz) n++; close(fd); }
        setfsuid(0); setfsgid(0);
    }
    closedir(d);
    say("lol-rootd: nm import: %d profile(s) copied to %s", n, dst);
}

/* ---- ROOTD_SIG_INSTALL (42): a new build into the host's /boot/lisp ------- */
/*
 * The host's GRUB boots /boot/lisp/{bzImage,initramfs.cpio} (doc/micro-distro.org,
 * "Booting from the host's GRUB"). Those files are root's, on the host's root
 * filesystem, which we only ever see read-only — so updating the image used to
 * mean booting Debian for one `sudo cp`. Now the environment copies a finished
 * build into ~/.lol/stage/ and sends us this signal (update.lisp).
 *
 * Like the other requests, it carries nothing: the source is ALWAYS the user's
 * <home>/.lol/stage/, the destination ALWAYS /boot/lisp/, the names fixed below.
 * The source is opened AS THE USER (setfsuid), with O_NOFOLLOW, so a stage file
 * that is a symlink to /etc/shadow, say, is refused rather than copied where GRUB
 * reads. Each file must look like what it claims to be — a bzImage has "MZ" at 0
 * and "HdrS" at 0x202 (the x86 boot protocol, linux/Documentation/arch/x86/
 * boot.rst), a newc cpio "070701" at 0 — which catches a half-written build, not
 * a malicious one: whoever may install an image may run any code as root at the
 * next boot anyway. That is the point of the request, and file:../../doc/storage.org::#lol-rootd-process-stays
 * says so.
 *
 * Writing: /mnt/host is a read-only BIND view of a superblock that is read-write
 * (our /home lives on it), so a bind remount without MS_RDONLY makes the view
 * writable for the copy and another puts it back. Each file goes to .NAME.new
 * (fsync'd) first; only when all three are written does the old NAME become
 * NAME.prev and .NAME.new become NAME — a failed copy leaves the installed image
 * as it was, and the previous one stays at hand for a rollback from Debian.
 *
 * The answer goes to /tmp/lol-install.status, written as the user: "ok" or
 * "error: …" on one line. update.lisp removes it, signals, and waits for it.
 */
#define ROOTD_SIG_INSTALL 42
static volatile sig_atomic_t want_install = 0;
static void on_install(int sig) { (void)sig; want_install = 1; }

struct stage_file { const char *name; long long min, max; const char *magic; long off; };
static const struct stage_file stage_files[] = {
    { "bzImage",        1 << 20, 64LL << 20, "HdrS",    0x202 },
    { "initramfs.cpio", 1 << 20,  2LL << 30, "070701",  0 },
    { "build-info",     8,        4096,      "(:stamp", 0 },
};
#define NSTAGE (int)(sizeof stage_files / sizeof stage_files[0])

static void install_status(uid_t uid, gid_t gid, const char *fmt, ...) {
    char line[400];
    va_list ap;
    va_start(ap, fmt); vsnprintf(line, sizeof line, fmt, ap); va_end(ap);
    say("lol-rootd: install: %s", line);
    setfsgid(gid); setfsuid(uid);
    int fd = open("/tmp/lol-install.status",
                  O_WRONLY | O_CREAT | O_TRUNC | O_NOFOLLOW | O_CLOEXEC, 0600);
    setfsuid(0); setfsgid(0);
    if (fd < 0) return;
    size_t len = strlen(line);
    line[len] = '\n';                           /* vsnprintf left room: len < 400 */
    if (write(fd, line, len + 1) < 0) { /* nothing more to tell anyone */ }
    close(fd);
}

/* Copy all of IN (from offset 0) into a new file at TO; fsync it. 0 or an errno. */
static int copy_fd_to(int in, const char *to) {
    static char buf[1 << 20];
    int out = open(to, O_WRONLY | O_CREAT | O_TRUNC | O_NOFOLLOW | O_CLOEXEC, 0644);
    if (out < 0) return errno;
    int err = 0;
    if (lseek(in, 0, SEEK_SET) != 0) err = errno;
    for (ssize_t n; !err && (n = read(in, buf, sizeof buf)) != 0; ) {
        if (n < 0) { if (errno != EINTR) err = errno; continue; }
        for (ssize_t done = 0; !err && done < n; ) {
            ssize_t w = write(out, buf + done, (size_t)(n - done));
            if (w < 0) { if (errno != EINTR) err = errno; } else done += w;
        }
    }
    if (!err && fsync(out) != 0) err = errno;
    if (close(out) != 0 && !err) err = errno;
    return err;
}

static void do_install(uid_t uid, gid_t gid, const char *home) {
    static const char *dir = "/mnt/host/boot/lisp";
    int fds[NSTAGE];
    for (int i = 0; i < NSTAGE; i++) fds[i] = -1;

    /* 1. open and check every stage file, as the user */
    for (int i = 0; i < NSTAGE; i++) {
        const struct stage_file *s = &stage_files[i];
        char path[400], head[8] = { 0 };
        struct stat st;
        snprintf(path, sizeof path, "%s/.lol/stage/%s", home, s->name);
        setfsgid(gid); setfsuid(uid);
        fds[i] = open(path, O_RDONLY | O_NOFOLLOW | O_CLOEXEC);
        setfsuid(0); setfsgid(0);
        const char *why = NULL;
        if (fds[i] < 0) why = strerror(errno);
        else if (fstat(fds[i], &st) != 0 || !S_ISREG(st.st_mode)) why = "not a regular file";
        else if (st.st_size < s->min || st.st_size > s->max) why = "implausible size";
        else if (pread(fds[i], head, strlen(s->magic), s->off) != (ssize_t)strlen(s->magic)
                 || memcmp(head, s->magic, strlen(s->magic)))
            why = "wrong magic (not a finished build?)";
        else if (i == 0 && pread(fds[i], head, 2, 0) == 2 && memcmp(head, "MZ", 2))
            why = "no MZ header (not an EFI bzImage)";
        if (why) {
            install_status(uid, gid, "error: %s: %s", path, why);
            for (int j = 0; j <= i; j++) if (fds[j] >= 0) close(fds[j]);
            return;
        }
    }

    /* 2. the host's /boot, writable for a moment */
    if (mount(NULL, "/mnt/host", NULL, MS_REMOUNT | MS_BIND | MS_NOSUID | MS_NODEV, NULL) != 0) {
        install_status(uid, gid, "error: remounting /mnt/host read-write: %s", strerror(errno));
        for (int i = 0; i < NSTAGE; i++) close(fds[i]);
        return;
    }
    int err = 0;
    const char *failed = "";
    struct stat dst;
    if (mkdir(dir, 0755) != 0 && errno != EEXIST) { err = errno; failed = dir; }
    else if (lstat(dir, &dst) != 0 || !S_ISDIR(dst.st_mode)) { err = ENOTDIR; failed = dir; }

    /* 3. every file to .NAME.new, then 4. all of them into place */
    char tmp[NSTAGE][300], fin[NSTAGE][300], prev[sizeof fin[0] + 8];
    for (int i = 0; i < NSTAGE; i++) {
        snprintf(tmp[i], sizeof tmp[i], "%s/.%s.new", dir, stage_files[i].name);
        snprintf(fin[i], sizeof fin[i], "%s/%s", dir, stage_files[i].name);
    }
    for (int i = 0; !err && i < NSTAGE; i++)
        if ((err = copy_fd_to(fds[i], tmp[i]))) failed = tmp[i];
    for (int i = 0; !err && i < NSTAGE; i++) {
        snprintf(prev, sizeof prev, "%s.prev", fin[i]);
        if (rename(fin[i], prev) != 0 && errno != ENOENT) { err = errno; failed = prev; }
        else if (rename(tmp[i], fin[i]) != 0) { err = errno; failed = fin[i]; }
    }
    if (err) for (int i = 0; i < NSTAGE; i++) unlink(tmp[i]);
    int dfd = open(dir, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    if (dfd >= 0) { fsync(dfd); close(dfd); }
    for (int i = 0; i < NSTAGE; i++) close(fds[i]);

    /* 5. read-only again — before answering, so "ok" means it is all on disk */
    if (mount(NULL, "/mnt/host", NULL, MS_REMOUNT | MS_BIND | MS_RDONLY | MS_NOSUID | MS_NODEV, NULL) != 0)
        say("lol-rootd: install: read-only remount of /mnt/host failed: %s", strerror(errno));
    if (err) install_status(uid, gid, "error: %s: %s", failed, strerror(err));
    else     install_status(uid, gid, "ok");
}

/* ---- ROOTD_SIG_BACKLIGHT (43): the panel's brightness --------------------- */
/*
 * On the laptop the backlight is a PWM signal the GPU's display engine sends to
 * the panel: a counter runs from 0 to FREQ and the light is on while it is below
 * DUTY, so DUTY / FREQ is the brightness. Debian's i915 driver writes exactly
 * that register (its /sys/class/backlight/intel_backlight); we have no i915 —
 * the screen is efifb, the firmware's framebuffer — but the firmware switched
 * the PWM on before handing over and nobody has touched it since, so one write
 * of DUTY is all a brightness change is (file:../../doc/kernel-config.org::#brightness-keys-new-tag).
 *
 * The registers are in the GPU's first PCI BAR, which sysfs offers as a file,
 * /sys/bus/pci/devices/0000:00:02.0/resource0, to mmap(2). Root's alone (0600),
 * and rightly: whoever maps that BAR can make the GPU read and write any memory.
 * So the user asks, and asks only for a number: sigqueue(2)'s payload is the new
 * brightness in PERMILLE (0..1000); -1 asks what it is now and changes nothing.
 *
 * Which registers: i915's BXT_BLC_PWM_CTL/FREQ/DUTY (drivers/gpu/drm/i915/display/
 * intel_backlight_regs.h), at 0xC8250/54/58 for controller 0 and 0xC8350/54/58
 * for controller 1. i915 uses them on every PCH from Cannon Point on (its
 * cnp_setup_backlight). Older PCHs keep a DIFFERENT register at the same 0xC8254,
 * so we check the PCH first — the ISA bridge at 00:1f.0, its device id masked as
 * intel_pch.c does — and refuse anything not on the list. Then we use the first
 * controller the firmware ENABLED with a nonzero FREQ, and honour its polarity bit
 * (active-low: DUTY counts the dark part).
 *
 * The floor is 1 %: DUTY 0 switches the panel's light off entirely, which on a
 * laptop with no other screen is a way to lose it. Exactly 0 is still accepted:
 * that is the idle blanking (lock.lisp), which lights the panel again at the
 * first key — 1 to 9 are raised to 10.
 *
 * The answer goes to /tmp/lol-backlight.status, written as the user, one line:
 *   "ok PERMILLE DUTY FREQ CONTROLLER"   or   "error: why".
 */
#define ROOTD_SIG_BACKLIGHT 43
#define BL_GPU "/sys/bus/pci/devices/0000:00:02.0"
#define BL_PCH "/sys/bus/pci/devices/0000:00:1f.0/device"
#define BL_PAGE 0xC8000L                       /* the 4 KiB page holding the PWM registers */
static volatile sig_atomic_t want_backlight = 0;
static volatile long backlight_permille = -1;

static void on_backlight(int sig, siginfo_t *si, void *ctx) {
    (void)sig; (void)ctx;
    if (si->si_code == SI_QUEUE && (si->si_uid == rootd_uid || si->si_uid == 0)) {
        backlight_permille = (long)(intptr_t)si->si_value.sival_ptr;
        want_backlight = 1;
    }
}

static void user_status(const char *path, uid_t uid, gid_t gid, const char *line) {
    setfsgid(gid); setfsuid(uid);
    int fd = open(path, O_WRONLY | O_CREAT | O_TRUNC | O_NOFOLLOW | O_CLOEXEC, 0600);
    setfsuid(0); setfsgid(0);
    if (fd < 0) return;
    if (write(fd, line, strlen(line)) < 0 || write(fd, "\n", 1) < 0) { /* no one to tell */ }
    close(fd);
}

static long sysfs_hex(const char *path) {
    char buf[32];
    if (slurp(path, buf, sizeof buf) <= 0) return -1;
    return strtol(buf, NULL, 16);
}

/* PCH device-id types (id & 0xff80) that use the BXT-style PWM registers:
 * intel_pch.c's CNP, CNP-LP, CMP, CMP2, CMP-V, ICP, ICP2, MCC, TGP, TGP2, JSP,
 * ADP, ADP2, ADP3, ADP4. */
static int pch_has_bxt_pwm(long id) {
    static const long types[] = { 0xA300, 0x9D80, 0x0280, 0x0680, 0xA380, 0x3480, 0x3880,
                                  0x4B00, 0xA080, 0x4380, 0x4D80, 0x7A80, 0x5180, 0x7A00,
                                  0x5480 };
    for (size_t i = 0; i < sizeof types / sizeof types[0]; i++)
        if ((id & 0xff80) == types[i]) return 1;
    return 0;
}

static void do_backlight(uid_t uid, gid_t gid, long permille) {
    const char *status = "/tmp/lol-backlight.status";
    char line[160];
    long vendor = sysfs_hex(BL_GPU "/vendor"), class = sysfs_hex(BL_GPU "/class");
    long pch = sysfs_hex(BL_PCH);
    if (vendor != 0x8086 || (class >> 16) != 0x03) {
        user_status(status, uid, gid, "error: no Intel GPU at 00:02.0"); return;
    }
    if (!pch_has_bxt_pwm(pch)) {
        snprintf(line, sizeof line, "error: PCH %04lx is not one whose PWM registers we know", pch);
        user_status(status, uid, gid, line); return;
    }
    int fd = open(BL_GPU "/resource0", O_RDWR | O_SYNC | O_CLOEXEC);
    if (fd < 0) {
        snprintf(line, sizeof line, "error: resource0: %s", strerror(errno));
        user_status(status, uid, gid, line); return;
    }
    volatile uint32_t *page = mmap(NULL, 4096, PROT_READ | PROT_WRITE, MAP_SHARED, fd, BL_PAGE);
    close(fd);                                  /* the mapping outlives the fd */
    if (page == MAP_FAILED) {
        snprintf(line, sizeof line, "error: mmap: %s", strerror(errno));
        user_status(status, uid, gid, line); return;
    }
    int controller = -1;
    uint32_t ctl = 0, freq = 0, duty = 0;
    for (int c = 0; c < 2 && controller < 0; c++) {
        size_t base = (0x250 + 0x100 * c) / 4;  /* CTL, FREQ, DUTY: three words */
        ctl = page[base]; freq = page[base + 1]; duty = page[base + 2];
        if ((ctl & (1u << 31)) && freq > 0 && duty <= freq) controller = c;
    }
    if (controller < 0) {
        user_status(status, uid, gid, "error: no PWM controller enabled by the firmware");
        munmap((void *)page, 4096); return;
    }
    int active_low = (ctl >> 29) & 1;
    if (permille >= 0) {
        if (permille > 0 && permille < 10) permille = 10;
        if (permille > 1000) permille = 1000;
        uint32_t on = (uint32_t)(((uint64_t)freq * permille + 500) / 1000);
        page[(0x258 + 0x100 * controller) / 4] = active_low ? freq - on : on;
        duty = page[(0x258 + 0x100 * controller) / 4];
    }
    uint32_t lit = active_low ? freq - duty : duty;
    snprintf(line, sizeof line, "ok %ld %u %u %d",
             (long)(((uint64_t)lit * 1000 + freq / 2) / freq), duty, freq, controller);
    munmap((void *)page, 4096);
    user_status(status, uid, gid, line);
    if (permille >= 0) say("lol-rootd: backlight %s", line + 3);
}

/* ---- ROOTD_SIG_SUSPEND (44): suspend to idle ------------------------------ */
/*
 * /sys/power/state is root's (0644). Writing "freeze" to it is SUSPEND-TO-IDLE
 * (s2idle): the kernel freezes every user process (the Lisp too), suspends the
 * devices, and parks every CPU in its deepest idle state until an interrupt from
 * a wakeup source — the lid opening, the power button, a key, the RTC alarm.
 * The write RETURNS ONLY AFTER THE WAKE, so the answer below is written then.
 *
 * Why "freeze" and not "mem": "mem" means whatever /sys/power/mem_sleep says,
 * which on many laptops is S3 ("deep") — the firmware powers the display engine
 * off, and nothing here can bring it back: there is no i915 to re-program the
 * panel, efifb only knows the framebuffer the firmware left. s2idle leaves the
 * display hardware as it was. Whether the panel survives even that is the
 * question file:../../doc/kernel-config.org::#suspend-new-tag-35 records.
 *
 * The payload is a wake alarm in SECONDS (0: none), set through the CMOS RTC's
 * /sys/class/rtc/rtc0/wakealarm ("+N" = N seconds from now; "0" clears it). It
 * exists for the tests (a QEMU guest has no lid to open) and for "suspend for an
 * hour". The answer goes to /tmp/lol-suspend.status as the user:
 *   "ok SLEPT_MS"  — how long the machine was asleep (CLOCK_BOOTTIME counts the
 *                    sleep, CLOCK_MONOTONIC does not; the difference is it), or
 *   "error: why".
 */
#define ROOTD_SIG_SUSPEND 44
static volatile sig_atomic_t want_suspend = 0;
static volatile long suspend_wake_seconds = 0;

static void on_suspend(int sig, siginfo_t *si, void *ctx) {
    (void)sig; (void)ctx;
    if (si->si_code == SI_QUEUE && (si->si_uid == rootd_uid || si->si_uid == 0)) {
        suspend_wake_seconds = (long)(intptr_t)si->si_value.sival_ptr;
        want_suspend = 1;
    }
}

/* Write TEXT to a sysfs file; 0 or an errno. */
static int sysfs_write(const char *path, const char *text) {
    int fd = open(path, O_WRONLY | O_CLOEXEC);
    if (fd < 0) return errno;
    int err = 0;
    if (write(fd, text, strlen(text)) < 0) err = errno;
    if (close(fd) != 0 && !err) err = errno;
    return err;
}

static long long sleep_gap_ms(void) {          /* BOOTTIME - MONOTONIC, in ms */
    struct timespec b, m;
    clock_gettime(CLOCK_BOOTTIME, &b);
    clock_gettime(CLOCK_MONOTONIC, &m);
    return ((long long)b.tv_sec - m.tv_sec) * 1000 + (b.tv_nsec - m.tv_nsec) / 1000000;
}

static void do_suspend(uid_t uid, gid_t gid, long wake_seconds) {
    const char *status = "/tmp/lol-suspend.status";
    char line[160];
    int err;
    if (wake_seconds > 0) {
        char alarm[32];
        snprintf(alarm, sizeof alarm, "+%ld", wake_seconds);
        sysfs_write("/sys/class/rtc/rtc0/wakealarm", "0");   /* a set alarm refuses "+N" */
        if ((err = sysfs_write("/sys/class/rtc/rtc0/wakealarm", alarm))) {
            snprintf(line, sizeof line, "error: wake alarm: %s", strerror(err));
            user_status(status, uid, gid, line); return;
        }
    }
    sync();                                     /* a sleep that never wakes loses nothing */
    say("lol-rootd: suspending (s2idle)%s", wake_seconds > 0 ? ", wake alarm set" : "");
    long long before = sleep_gap_ms();
    err = sysfs_write("/sys/power/state", "freeze");
    long long slept = sleep_gap_ms() - before;
    if (wake_seconds > 0) sysfs_write("/sys/class/rtc/rtc0/wakealarm", "0");
    if (err) snprintf(line, sizeof line, "error: /sys/power/state: %s", strerror(err));
    else     snprintf(line, sizeof line, "ok %lld", slept);
    say("lol-rootd: suspend: %s", line);
    user_status(status, uid, gid, line);
}

/* ---- ROOTD_SIG_AUTH (45): is this the user's password? -------------------- */
/*
 * The screen lock (lock.lisp) unlocks with the user's own Debian password. Its
 * hash is in the host's /etc/shadow, readable only by root and group "shadow" —
 * so the user's Lisp cannot check it, and we do not check it ourselves either:
 * Debian's hashes are yescrypt, which no libc here implements. Debian's own
 * helper does it — /usr/sbin/unix_chkpwd, the program every Debian screen locker
 * runs through PAM: password on stdin, exit status 0 for "right".
 *
 * THE ONE REQUEST THAT CARRIES DATA. Every other request is a signal and at most
 * one number; a password does not fit in a number. So: the Lisp makes a FIFO,
 * /tmp/lol-auth (mode 0600, its own), sends this signal, and writes the password
 * into the FIFO. We open it non-blocking WITHOUT following a symlink, check it is
 * a FIFO the user owns that nobody else can open, read at most AUTH_MAX bytes,
 * and never parse them: they go, unread, to unix_chkpwd's stdin. Its exit status
 * is the only thing we look at. The buffer is wiped. file:../../doc/storage.org::#password-check
 *
 * unix_chkpwd runs in the host's world, with the least it needs: a child of ours
 * makes a private mount namespace, binds /dev and /proc onto /mnt/host's, chroots
 * into /mnt/host, and becomes the USER with group "shadow" — exactly what Debian's
 * setgid-shadow unix_chkpwd is when a locker runs it. (/mnt/host is nosuid, so the
 * file's own setgid bit is ignored; we set the group instead. lol-rootd has no
 * supplementary groups — the kernel starts PID 1 with none and we fork before
 * preinit takes the user's — so none leak in.) unix_chkpwd only checks the
 * password of the user it runs as, so nothing else can be asked.
 *
 * A wrong password costs AUTH_FAIL_DELAY seconds before the answer — guessing
 * by hand stays slow. The answer, as the user, in /tmp/lol-auth.status:
 *   "ok" | "fail" | "error: why".
 */
#define ROOTD_SIG_AUTH 45
#define AUTH_FIFO "/tmp/lol-auth"
#define AUTH_MAX 512                            /* unix_chkpwd's own MAXPASS */
#define AUTH_FAIL_DELAY 2
static volatile sig_atomic_t want_auth = 0;
static void on_auth(int sig) { (void)sig; want_auth = 1; }

/* The gid of group NAME in the host's /etc/group, or -1. */
static long host_group(const char *name) {
    FILE *f = fopen("/mnt/host/etc/group", "r");
    if (!f) return -1;
    char buf[1024];
    long gid = -1;
    size_t n = strlen(name);
    while (gid < 0 && fgets(buf, sizeof buf, f)) {
        char *colon = strchr(buf, ':');
        if (colon && (size_t)(colon - buf) == n && !strncmp(buf, name, n)) {
            char *g = strchr(colon + 1, ':');   /* name:x:GID:members */
            if (g) gid = strtol(g + 1, NULL, 10);
        }
    }
    fclose(f);
    return gid;
}

/* Read the password from the FIFO into BUF; its length, or -1 with WHY set. */
static int auth_read(uid_t uid, char *buf, const char **why) {
    int fd = open(AUTH_FIFO, O_RDONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC);
    if (fd < 0) { *why = errno == ELOOP ? "a symlink, refused" : strerror(errno); return -1; }
    struct stat st;
    if (fstat(fd, &st) != 0 || !S_ISFIFO(st.st_mode) || st.st_uid != uid
        || (st.st_mode & 077)) {
        close(fd); *why = "not a private FIFO of the user's"; return -1;
    }
    /* A FIFO opened for reading with no writer yet does not report hang-up
     * (Linux tracks whether a writer ever came), so poll waits for the data. */
    int len = 0;
    for (;;) {
        struct pollfd p = { .fd = fd, .events = POLLIN };
        int r = poll(&p, 1, 5000);
        if (r == 0) { close(fd); *why = "no password arrived"; return -1; }
        if (r < 0) { if (errno == EINTR) continue; close(fd); *why = strerror(errno); return -1; }
        ssize_t n = read(fd, buf + len, AUTH_MAX - 1 - len);
        if (n > 0) { len += (int)n; if (len >= AUTH_MAX - 1) break; continue; }
        if (n == 0) break;                      /* the writer closed: all of it is here */
        if (errno != EAGAIN && errno != EINTR) { close(fd); *why = strerror(errno); return -1; }
    }
    close(fd);
    buf[len] = 0;
    return len;
}

static void do_auth(uid_t uid, gid_t gid) {
    const char *status = "/tmp/lol-auth.status";
    char pw[AUTH_MAX];
    const char *why = NULL;
    char line[200];
    int len = auth_read(uid, pw, &why);
    unlink(AUTH_FIFO);
    long shadow = host_group("shadow");
    if (len >= 0 && shadow < 0) why = "no group shadow in the host's /etc/group";
    if (len < 0 || shadow < 0) {
        explicit_bzero(pw, sizeof pw);
        snprintf(line, sizeof line, "error: %s", why);
        user_status(status, uid, gid, line); return;
    }
    int in[2];
    if (pipe2(in, O_CLOEXEC) != 0) {
        explicit_bzero(pw, sizeof pw);
        snprintf(line, sizeof line, "error: pipe: %s", strerror(errno));
        user_status(status, uid, gid, line); return;
    }
    pid_t child = fork();
    if (child == 0) {
        /* The host's world, for this child only. */
        /* Exit 100+N names the step N that failed (the parent reports it). */
        int nul = open("/dev/null", O_RDWR);
        if (unshare(CLONE_NEWNS) != 0) _exit(101);
        if (mount(NULL, "/", NULL, MS_REC | MS_PRIVATE, NULL) != 0) _exit(102);
        if (mount("/dev", "/mnt/host/dev", NULL, MS_BIND | MS_REC, NULL) != 0) _exit(103);
        if (mount("/proc", "/mnt/host/proc", NULL, MS_BIND | MS_REC, NULL) != 0) _exit(104);
        if (chroot("/mnt/host") != 0 || chdir("/") != 0) _exit(105);
        if (setresgid((gid_t)shadow, (gid_t)shadow, (gid_t)shadow) != 0) _exit(106);
        if (setresuid(uid, uid, uid) != 0) _exit(107);
        dup2(in[0], 0);
        if (nul >= 0) { dup2(nul, 1); dup2(nul, 2); }
        char *argv[] = { "unix_chkpwd", cfg_user, "nonull", NULL };
        char *envp[] = { "PATH=/usr/sbin:/usr/bin:/sbin:/bin", NULL };
        execve("/usr/sbin/unix_chkpwd", argv, envp);
        _exit(121);
    }
    close(in[0]);
    if (child > 0) {
        /* The password and its NUL, as unix_chkpwd's read_passwords expects. */
        if (write(in[1], pw, (size_t)len + 1) < 0) { /* it will see EOF and refuse */ }
    }
    close(in[1]);
    explicit_bzero(pw, sizeof pw);
    int ws = 0;
    if (child < 0) snprintf(line, sizeof line, "error: fork: %s", strerror(errno));
    else if (waitpid(child, &ws, 0) < 0) snprintf(line, sizeof line, "error: waitpid: %s", strerror(errno));
    else if (WIFEXITED(ws) && WEXITSTATUS(ws) == 0) snprintf(line, sizeof line, "ok");
    else if (WIFEXITED(ws) && WEXITSTATUS(ws) > 100 && WEXITSTATUS(ws) < 110) {
        static const char *steps[] = { "", "unshare", "private mounts", "bind /dev",
                                       "bind /proc", "chroot", "group shadow", "become the user" };
        snprintf(line, sizeof line, "error: entering the host's root: %s failed",
                 steps[WEXITSTATUS(ws) - 100]);
    }
    else if (WIFEXITED(ws) && WEXITSTATUS(ws) == 121) snprintf(line, sizeof line, "error: no /usr/sbin/unix_chkpwd on the host");
    else { sleep(AUTH_FAIL_DELAY); snprintf(line, sizeof line, "fail"); }
    say("lol-rootd: password check: %s", line);
    user_status(status, uid, gid, line);
}

static pid_t start_rootd(uid_t uid, gid_t gid, const char *home, int have_disk) {
    pid_t pid = fork();
    if (pid != 0) return pid;                   /* parent (or fork failed: -1) */
    prctl(PR_SET_NAME, "lol-rootd");
    /* Real uid = the user, effective + saved uid = root. kill(2) lets a sender
     * signal a process whose REAL (or saved) uid equals the sender's, so the
     * user's Lisp may send us SIGUSR1 — yet with euid 0 we keep root's powers. */
    setresuid(uid, 0, 0);
    rootd_uid = uid;
    signal(SIGUSR1, on_usr1);
    {
        struct sigaction sa;
        memset(&sa, 0, sizeof sa);
        sa.sa_sigaction = on_settime;
        sa.sa_flags = SA_SIGINFO;
        sigaction(ROOTD_SIG_SETTIME, &sa, NULL);
        signal(ROOTD_SIG_NMIMPORT, on_nmimport);
        signal(ROOTD_SIG_INSTALL, on_install);
        sa.sa_sigaction = on_backlight;
        sigaction(ROOTD_SIG_BACKLIGHT, &sa, NULL);
        sa.sa_sigaction = on_suspend;
        sigaction(ROOTD_SIG_SUSPEND, &sa, NULL);
        signal(ROOTD_SIG_AUTH, on_auth);
    }
    for (;;) {
        if (want_settime)  { want_settime = 0;  do_settime(); }
        if (want_nmimport) { want_nmimport = 0; do_nmimport(uid, gid); }
        if (want_install)  { want_install = 0;  if (have_disk) do_install(uid, gid, home); }
        if (want_backlight) { want_backlight = 0; do_backlight(uid, gid, backlight_permille); }
        if (want_suspend)  { want_suspend = 0;  do_suspend(uid, gid, suspend_wake_seconds); }
        if (want_auth && have_disk) { want_auth = 0; do_auth(uid, gid); }
        want_auth = 0;
        if (want_shutdown) {
            sync();
            if (have_disk) {
                /* Remounting the SUPERBLOCK read-only (no MS_BIND) affects both
                 * /home and /mnt/host — they are one filesystem. */
                if (mount(NULL, "/home", NULL, MS_REMOUNT | MS_RDONLY, NULL) != 0)
                    say("lol-rootd: read-only remount failed: %s (synced anyway)", strerror(errno));
                else
                    say("lol-rootd: disk remounted read-only — safe to power off");
            }
            want_shutdown = 0;
        }
        give_devices(uid, gid);
        sleep(1);                               /* a signal cuts this short */
    }
}

/* ---- becoming the user, keeping five capabilities ----------------------- */
/*
 * A capability is one slice of root's power. The Lisp still needs a few:
 *   CAP_SYS_BOOT          reboot(2) — the power-off menu entry
 *   CAP_NET_ADMIN         SIOCSIFADDR/SIOCSIFFLAGS — bring eth0 up (net.lisp)
 *   CAP_NET_RAW           SO_BINDTODEVICE — DHCP on eth0 (dhcp.lisp)
 *   CAP_NET_BIND_SERVICE  bind UDP port 68 (< 1024) — the DHCP client port
 *   CAP_SYS_TTY_CONFIG    KDSETMODE on /dev/tty0 — KD_GRAPHICS (src/graphics/fb.lisp)
 * Notably absent: CAP_DAC_OVERRIDE (read/write any file) and CAP_SYS_ADMIN
 * (mount …). So file access is checked exactly as for the user.
 *
 * Capabilities normally do not survive execve() for a non-root program. The
 * AMBIENT set (Linux 4.3+) is the mechanism that makes them survive: a cap that
 * is permitted + inheritable + ambient is handed to the new program as
 * permitted + effective. Sequence:
 *   PR_SET_KEEPCAPS   so setuid() away from 0 does not wipe the permitted set
 *   setgroups/setresgid/setresuid   become the user (gid first: after the uid
 *                     change we could no longer change gids)
 *   capset            permitted = inheritable = effective = the five
 *   PR_CAP_AMBIENT_RAISE  each of the five
 */
static const int keep_caps[] = { CAP_SYS_BOOT, CAP_NET_ADMIN, CAP_NET_RAW,
                                 CAP_NET_BIND_SERVICE, CAP_SYS_TTY_CONFIG };
#define NKEEP (int)(sizeof keep_caps / sizeof keep_caps[0])

static int become_user(const struct user *u) {
    /* First shrink the BOUNDING set — the ceiling no later exec can exceed —
     * to the five, while we still hold CAP_SETPCAP to do so. */
    for (int c = 0; c <= CAP_LAST_CAP; c++) {
        int keep = 0;
        for (int i = 0; i < NKEEP; i++) keep |= (keep_caps[i] == c);
        if (!keep) prctl(PR_CAPBSET_DROP, c, 0, 0, 0);
    }
    if (prctl(PR_SET_KEEPCAPS, 1, 0, 0, 0) != 0 ||
        setgroups((size_t)u->ngroups, u->groups) != 0 ||
        setresgid(u->gid, u->gid, u->gid) != 0 ||
        setresuid(u->uid, u->uid, u->uid) != 0) {
        say("user: switching to uid %d failed: %s", (int)u->uid, strerror(errno));
        return 0;
    }
    /* musl has no libcap; the raw syscall takes a header + two 32-bit words. */
    struct __user_cap_header_struct hdr = { _LINUX_CAPABILITY_VERSION_3, 0 };
    struct __user_cap_data_struct data[2];
    memset(data, 0, sizeof data);
    for (int i = 0; i < NKEEP; i++) {
        int c = keep_caps[i];
        data[c / 32].permitted   |= 1u << (c % 32);
        data[c / 32].inheritable |= 1u << (c % 32);
        data[c / 32].effective   |= 1u << (c % 32);
    }
    if (syscall(SYS_capset, &hdr, data) != 0) say("user: capset failed: %s", strerror(errno));
    for (int i = 0; i < NKEEP; i++)
        if (prctl(PR_CAP_AMBIENT, PR_CAP_AMBIENT_RAISE, keep_caps[i], 0, 0) != 0)
            say("user: ambient cap %d failed: %s", keep_caps[i], strerror(errno));
    return 1;
}

int main(void) {
    /* Pseudo-filesystems. MS_NOSUID|MS_NODEV|MS_NOEXEC are good hygiene but
     * omitted here for didactic clarity. Errors are non-fatal. */
    mount("proc",     "/proc", "proc",     0, NULL);          /* /proc/self/exe etc. */
    mount("sysfs",    "/sys",  "sysfs",    0, NULL);
    mount("devtmpfs", "/dev",  "devtmpfs", 0, NULL);          /* populated /dev      */

    /* A real, size-limited scratch filesystem on /tmp (needs CONFIG_TMPFS=y).
     * The 5th arg is tmpfs-specific options: cap it at 64 MB, mode 1777. */
    mount("tmpfs",    "/tmp",  "tmpfs",    0, "size=64m,mode=1777");

    /* `ping' without privilege (2026-10-12): an ICMP "datagram" socket is allowed
     * only to groups inside net.ipv4.ping_group_range, and the kernel's default
     * range "1 0" is empty. Debian's systemd widens it at boot; nothing did here, so
     * ping failed in every container (which has no CAP_NET_RAW) even with a working
     * network. Same value systemd writes: every group. */
    {
        int fd = open("/proc/sys/net/ipv4/ping_group_range", O_WRONLY);
        if (fd >= 0) {
            if (write(fd, "0 2147483647", 12) != 12) say("ping_group_range: %s", strerror(errno));
            close(fd);
        }
    }

    /* Pseudo-terminals (tag #26 onward): a terminal pane, a container's shell,
     * anything that opens /dev/ptmx gets its slave end under /dev/pts — which
     * exists only once devpts is mounted. ptmxmode=666 so the user can open it. */
    mkdir("/dev/pts", 0755);
    mount("devpts",   "/dev/pts", "devpts", MS_NOSUID | MS_NOEXEC, "mode=620,ptmxmode=666");
    /* POSIX shared memory (shm_open) lives in a tmpfs at /dev/shm; Chrome and
     * PostgreSQL both need it. */
    mkdir("/dev/shm", 01777);
    mount("tmpfs",    "/dev/shm", "tmpfs", MS_NOSUID | MS_NODEV, "mode=1777");
    /* The four symlinks udev would make: devtmpfs has none of them, and bash's
     * process substitution <(cmd) hands its child a /dev/fd/N path — without
     * /dev/fd every login shell in a terminal pane printed "bash: /dev/fd/63: No
     * such file or directory" (doc/terminal.org). Containers bind this /dev. */
    symlink("/proc/self/fd",   "/dev/fd");
    symlink("/proc/self/fd/0", "/dev/stdin");
    symlink("/proc/self/fd/1", "/dev/stdout");
    symlink("/proc/self/fd/2", "/dev/stderr");

    /* SBCL's generational GC uses write-protected pages + a SIGSEGV handler as
     * its write barrier; it handles each fault and resumes. Otherwise the kernel
     * logs every one as "lisp[1]: segfault ..." onto the console. Silence those
     * unhandled-signal messages so the console stays readable. */
    {
        FILE *f = fopen("/proc/sys/debug/exception-trace", "w");
        if (f) { fputs("0\n", f); fclose(f); }
    }

    /* If PID 1 ever exits, the kernel panics — and with the console in
     * KD_GRAPHICS the panic is drawn nowhere: the last frame just stays on screen,
     * which is indistinguishable from a hang. Reboot 10 s after a panic instead;
     * the reason is in ~/.lol/log (session-log.lisp, doc/diagnostics.org). Only
     * root may write this, so it is set here, before preinit drops to the user. */
    {
        FILE *f = fopen("/proc/sys/kernel/panic", "w");
        if (f) { fputs("10\n", f); fclose(f); }
    }

    /* Storage and identity (doc/storage.org). */
    read_config();
    int have_disk = mount_storage();
    if (have_disk) merge_host_hosts();
    struct user u = { 0 };
    if (have_disk) {
        u = lookup_user(cfg_user);
        if (!u.ok) say("user: '%s' not in the host's /etc/passwd — staying root", cfg_user);
    }

    /* The environment the Lisp sees. HOME matters most: (user-homedir-pathname)
     * and the file manager both start there. */
    static char env_home[300], env_user[100], env_rootd[40];
    snprintf(env_home, sizeof env_home, "HOME=%s", u.ok ? u.home : "/");
    snprintf(env_user, sizeof env_user, "USER=%s", u.ok ? cfg_user : "root");
    /* Fixed slots first; optional ones are appended at N and the array stays
     * NULL-terminated because it is zero-initialised past them. */
    char *envp[8] = { env_home, env_user, "PATH=/sbin", "TERM=linux" };
    int n_env = 4;
    env_rootd[0] = 0;

    /* QEMU's net-REPL switch (net.lisp, NET-REPL-WANTED-P). The fw_cfg files are
     * readable by root only (0400), and the Lisp may run as the user, so we read
     * it here, while still root, and hand it down as LOL_NETREPL=1. */
    {
        char sw[8];
        if (slurp("/sys/firmware/qemu_fw_cfg/by_name/opt/lol/netrepl/raw", sw, sizeof sw) > 0
            && sw[0] == '1')
            envp[n_env++] = "LOL_NETREPL=1";
    }

    give_resolv_conf(u.uid, u.gid, u.ok);
    if (u.ok) {
        give_devices(u.uid, u.gid);
        pid_t rootd = start_rootd(u.uid, u.gid, u.home, have_disk);
        if (rootd > 0) {
            snprintf(env_rootd, sizeof env_rootd, "LOL_ROOTD_PID=%d", (int)rootd);
            envp[n_env++] = env_rootd;
        }
        if (become_user(&u)) {
            say("user: now %s (uid %d gid %d, %d groups), home %s",
                cfg_user, (int)u.uid, (int)u.gid, u.ngroups, u.home);
            if (chdir(u.home) != 0) chdir("/");
        }
    }

    /* Become the Lisp supervisor. argv[0] is conventional; no "worker"
     * argument means "run as the supervisor" (see the Lisp toplevel).
     *
     * --dynamic-space-size: the Lisp heap's ceiling. SBCL's default is 1 GiB, and
     * running out is fatal (the GC cannot continue). The heap is reserved address
     * space, not memory: pages are only used once touched, so a larger ceiling
     * costs nothing until it is needed. 4 GiB on a 16 GiB laptop. The runtime
     * removes its own options from argv, so the Lisp still sees no role
     * argument. (LDB, the runtime's console debugger, is turned off from Lisp —
     * session-log.lisp, DISABLE-LDB — so every role gets it, not only PID 1.) */
    char *argv[] = { "/sbin/lisp", "--dynamic-space-size", "4GB", NULL };
    execve("/sbin/lisp", argv, envp);

    /* Only reached if execv failed — keep PID 1 alive so the kernel doesn't panic. */
    perror("preinit: execv /sbin/lisp failed");
    for (;;) pause();
    return 1;
}
