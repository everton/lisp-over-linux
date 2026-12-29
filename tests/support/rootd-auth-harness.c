/* rootd-auth-harness.c — lol-rootd's password check (ROOTD_SIG_AUTH, 45), the
 * REAL do_auth from initramfs/preinit.c, run on the host without root for
 * tests/host/lock-test.lisp. Twin of rootd-install-harness.c.
 *
 * Usage (always under `unshare -rm`: root of a private user + mount namespace):
 *     rootd-auth-harness HOSTDIR USER
 * Mounts a tmpfs on /mnt, binds HOSTDIR at /mnt/host read-only (preinit's shape),
 * then waits for signal 45 and runs do_auth(uid 0, gid 0) with cfg_user = USER.
 * HOSTDIR is a fake host root the test builds: etc/group with a "shadow" line
 * (gid 0: the namespace maps one gid), empty dev/ and proc/ to bind onto, and
 * usr/sbin/unix_chkpwd — a static stand-in (tests/support/fake-chkpwd.c) that says yes to
 * one password. The test writes the password into /tmp/lol-auth as the Lisp
 * does, and reads /tmp/lol-auth.status. SIGTERM ends it. (/tmp is the host's:
 * the test points both sides at the same path, as on the guest.)
 */
#define main preinit_main
#include "../../initramfs/preinit.c"
#undef main

static volatile sig_atomic_t done = 0;
static void on_term(int sig) { (void)sig; done = 1; }

int main(int argc, char **argv) {
    if (argc != 3) { fprintf(stderr, "usage: %s HOSTDIR USER\n", argv[0]); return 2; }
    if (mount("tmpfs", "/mnt", "tmpfs", 0, "mode=0755") != 0) { perror("tmpfs /mnt"); return 1; }
    if (mkdir("/mnt/host", 0755) != 0) { perror("mkdir /mnt/host"); return 1; }
    if (mount(argv[1], "/mnt/host", NULL, MS_BIND, NULL) != 0) { perror("bind"); return 1; }
    if (mount(NULL, "/mnt/host", NULL, MS_REMOUNT | MS_BIND | MS_RDONLY | MS_NOSUID | MS_NODEV, NULL) != 0) {
        perror("ro"); return 1;
    }
    snprintf(cfg_user, sizeof cfg_user, "%s", argv[2]);
    signal(ROOTD_SIG_AUTH, on_auth);
    signal(SIGTERM, on_term);
    printf("ready\n"); fflush(stdout);
    while (!done) {
        if (want_auth) { want_auth = 0; do_auth(0, 0); }
        msleep(20);
    }
    return 0;
}
