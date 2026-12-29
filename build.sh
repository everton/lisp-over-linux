#!/usr/bin/env bash
#
# build.sh — rebuild (and optionally boot) the SBCL-as-init micro-linux.
#
# The fast path rebuilds only the userland — the whole point of the "separate
# initrd" design: changing the Lisp does NOT need a kernel rebuild.
#
#   ./build.sh                 preinit + lisp-init + initramfs.cpio   (seconds)
#   ./build.sh --kernel        ALSO rebuild the kernel + BOOTX64.EFI  (minutes)
#   ./build.sh --run           build, then boot HEADLESS in QEMU and screenshot it
#   ./build.sh --interactive   build, then boot in a QEMU WINDOW you can type into
#   ./build.sh --kernel --run  the full cycle
#   ./build.sh --install-host  build, then copy kernel+cpio to /boot/lisp (sudo)
#                              for the host's GRUB entry — boot without the USB
#                              (in the environment's own terminal: SuperL-q instead)
#
# --run is non-interactive (boots, screenshots, kills QEMU) — for CI/quick checks.
# --install-host (-H) only copies the two files, and only if they changed; the
# GRUB menuentry itself is a one-time manual step (doc/micro-distro.org,
# "Booting from the host's GRUB").
# --interactive (-i) opens a real QEMU window: PID-1's console is tty0 (the
# framebuffer VT, per the console= cmdline), so you drive the REPL from that
# window; the launching terminal mirrors the serial/kernel log. It runs in the
# foreground until you pick "s) shut down" in the menu (QEMU exits) or close it.
#
# Flags combine in any order. Env:
#   QEMU_WAIT=<seconds>   (default 50) how long --run waits before the screenshot.
#   QEMU_DISPLAY=<gtk|sdl> (default gtk) the window backend for --interactive.
#   QEMU_ZOOM=fit         (gtk only) scale the guest display to the window — drag it
#                         bigger to magnify everything. (The environment's own text
#                         size is SuperL-= / SuperL-- / SuperL-0 — doc/fonts.org.)
#   LOL_FONT=<file.ttf>   the TrueType font to ship (default: the host's Cascadia Mono
#                         NF, else DejaVu Sans Mono); see step 2a' below.
#
# See doc/sbcl-init.org for the full explanation of every step.

set -euo pipefail

# ---- paths (the script locates itself; external trees are local symlinks) --
# MICRO is wherever this script lives, so the whole project is relocatable.
# KERNEL and SBCL are gitignored symlinks in the project root pointing at a
# Linux source tree and an SBCL source tree — create them with ./deps.sh
# (see README.org). Nothing here hardcodes $HOME.
MICRO="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
KERNEL="$MICRO/linux"
SBCL="$MICRO/sbcl"

SRC_DIR="$MICRO/src"                 # everything that ships: Lisp by subject, src/c/ for the C
INITRAMFS_DIR="$MICRO/initramfs"     # what the cpio is made of: its list, /etc, the data files
BUILD_DIR="$MICRO/build"             # everything this script generates but iso_root/ (gitignored)
mkdir -p "$BUILD_DIR"

# registry.lisp is loaded FIRST, with a plain (load), because it defines
# load-recording — the loader that captures each module's verbatim source into the
# image (the code browser's definition registry; see file:doc/code-browser.org::#model-layer-unit-code). The
# modules below are then loaded with (load-recording ...) instead of (load ...),
# which loads them identically AND records their source.
REGISTRY_SRC="$SRC_DIR/image/registry.lisp"

# The Lisp userland, split by concern and loaded IN THIS ORDER into the image.
# Ordering constraints: ansi before line-editor+repl (color helpers); line-editor
# before repl (the with-raw-mode macro) AND before shell (which reuses line-editor's
# *completer* / token-start / longest-common-prefix for Tab completion in the editor).
# The .lisp sources are baked into lisp-init by save-lisp-and-die; they are NOT
# shipped in the cpio (only the compiled binary is).
# The graphics toolkit is shared with the host runners in host/. host/x11.lisp is NOT
# baked in: the guest presents via lol.fb (the framebuffer).
LISP_SOURCES=(
  "$SRC_DIR/system/logcount-fix.lisp"        # FIRST: repairs SBCL's no-POPCNT LOGCOUNT (2.6.8+; qemu64 has
                                             #   no POPCNT; without this, compiling arithmetic crashes the guest)
  "$SRC_DIR/system/lol-home.lisp"            # ~/.lol: the ONE place naming where things are kept (lol-path),
                                             #   and the boot-time move from the old XDG layout — before every user
  "$SRC_DIR/formats/deflate.lisp"            # lol.deflate: DEFLATE/zlib/gzip WRITERS (gzips the last boot's logs)
  "$SRC_DIR/system/session-log.lisp"         # ~/.lol/log: session log, pulse, stall watcher, crash capture,
                                             #   per-boot archiving — early, so every later module can log
  "$SRC_DIR/image/sbcl-source.lisp"          # SBCL's OWN source, read from the disk on demand (the ./sbcl tree on /home)
  "$SRC_DIR/image/model.lisp"                # CLOS/introspection model: classes, GFs, categories, inspector
  "$SRC_DIR/browser/present.lisp"            # the drill-down present protocol + commands-for (uses model)
  "$SRC_DIR/browser/tour.lisp"               # the guided tour (subj-tour): stops = live definitions (doc/tour.org)
  "$SRC_DIR/browser/examples.lisp"           # didactic CLOS specimens (COLLIDE: a real 2-axis dispatch matrix)
  "$SRC_DIR/browser/stage.lisp"              # the COLLIDE stage (S3b): bodies, both-ways dispatch, eql enact
  "$SRC_DIR/browser/worker.lisp"             # a second PROCESS that contributes a view (doc/processes.org S2)
  "$SRC_DIR/graphics/ttf.lisp"               # lol.ttf: TrueType parser + anti-aliased rasteriser (doc/fonts.org)
  "$SRC_DIR/graphics/canvas.lisp"            # pixel buffer + font + draw-string + modifier predicates
  "$SRC_DIR/graphics/textview.lisp"          # editable text view (uses canvas)
  "$SRC_DIR/graphics/widgets.lisp"           # phase 3 toolkit: panel/list/scrollbar/grid/card (uses canvas)
  "$SRC_DIR/graphics/morph.lisp"             # lol.morph: morph/world/hand, events, damage repair (doc/morphic.org)
  "$SRC_DIR/graphics/fb.lisp"                # /dev/fb0 presenter + KD_GRAPHICS (uses canvas)
  "$SRC_DIR/editor/ansi.lisp"                # 16-color SGR helpers (used by line-editor + repl)
  "$SRC_DIR/editor/line-editor.lisp"         # the "poor man's readline" toolkit (with-raw-mode, read-escape,
                                             #   *completer* / token-start / longest-common-prefix) — before
                                             #   shell.lisp, which reuses them for Tab completion in the editor
  "$SRC_DIR/editor/clipboard.lisp"           # lol.clipboard: history + PRIMARY + rectangles (doc/clipboard.org)
  "$SRC_DIR/editor/paredit.lisp"             # lol.paredit: structural editing of Lisp, pure (doc/paredit.org)
  "$SRC_DIR/editor/org.lisp"                 # lol.org: Org's outline, folding, structure edits, pure (doc/org.org)
  "$SRC_DIR/system/sysinfo.lisp"             # systray data: battery (sysfs power_supply) + clock (doc/systray.org)
  "$SRC_DIR/formats/inflate.lisp"            # lol.inflate: DEFLATE / zlib / gzip in pure Lisp (gzip previews)
  "$SRC_DIR/formats/image.lisp"              # lol.image: PNG/GIF/BMP/... -> canvas pixels (image previews; uses inflate)
  "$SRC_DIR/files/files.lisp"                # the file system as data: lstat/readdir/rename/... via sb-unix + libc
                                             #   (doc/file-manager.org; after sysinfo for *utc-offset*)
  "$SRC_DIR/system/settings.lisp"            # ~/.lol/settings: the user's preferences, e.g. the font size (uses files)
  "$SRC_DIR/system/mixer.lisp"               # the sound card's mixer over ALSA control ioctls + the volume keys (doc/screencast.org; tag #29)
  "$SRC_DIR/files/file-views.lisp"           # folders & files as SUBJECTS: present/preview/commands (uses present + files)
  "$SRC_DIR/terminal/terminal.lisp"          # lol.terminal: the VT engine — bytes in, a grid of cells out (doc/terminal.org)
  "$SRC_DIR/terminal/pty.lisp"               # pseudo-terminals via posix_spawn: a program on a pty, as a session leader
  "$SRC_DIR/browser/shell.lisp"              # the drill-down accordion shell (uses present + canvas + textview + line-editor)
  "$SRC_DIR/files/file-manager.lisp"         # the file manager's keys, prompts and operations (uses shell + file-views)
  "$SRC_DIR/editor/org-mode.lisp"            # Org files: colour, the outline subject, links, keys (uses org + shell)
  "$SRC_DIR/terminal/runs.lisp"              # run a program, stream its output into a live pane (uses shell + ansi)
  "$SRC_DIR/terminal/containers.lisp"        # the host's Debian as a container: lol-ct's Lisp side (doc/containers.org)
  "$SRC_DIR/formats/json.lisp"               # lol.json: JSON in/out, objects as a class (doc/agent.org S5)
  "$SRC_DIR/agent/agent-wire.lisp"           # SSE framing + a plain-http transport (until/besides http.lisp)
  "$SRC_DIR/agent/agent.lisp"                # the agent: conversation, Messages client, tools, approval, (ask ...)
  "$SRC_DIR/agent/agent-ui.lisp"             # the agent in the environment: conversation panes, C-c C-a, tick
  "$SRC_DIR/agent/agent-tools.lisp"          # more tools: lisp-inspect/-applicable/-backtrace, browse, web-fetch (uses agent-ui)
  "$SRC_DIR/agent/agent-store.lisp"          # conversations saved to ~/.lol/agent/conversations, reopened from the Spotter
  "$SRC_DIR/terminal/terminal-pane.lisp"     # SUBJ-TERMINAL: the terminal as a pane (uses shell + terminal + pty)
  "$SRC_DIR/browser/morphic.lisp"            # the desk: the tiled shell as a morph, trail windows (uses morph + shell)
  "$SRC_DIR/browser/overlays.lisp"           # the modal cards as morphs: Spotter, menus/halo, clipboard, value prompt
  "$SRC_DIR/system/process.lisp"             # worker-main, spawn-worker, power-off
  "$SRC_DIR/graphics/framebuffer.lisp"       # draw-alien
  "$SRC_DIR/system/meminfo.lisp"             # report-memory (the "m" menu action)
  "$SRC_DIR/browser/fb-browser.lisp"         # run-browser-fb: the code browser on /dev/fb0 (uses shell+fb+line-editor)
  "$SRC_DIR/system/keyboard-layout.lisp"     # pt-BR under Right Alt, Caps Lock toggles: the host's X layouts in the console keymap (doc/input.org)
  "$SRC_DIR/web/web-cdp.lisp"                # the Chrome DevTools protocol over a pipe: JSON, base64, the process
  "$SRC_DIR/web/web.lisp"                    # the web pane: a headless Chrome tab as a subject (uses shell+fb-browser
                                             #   +image; doc/web-browser.org). Chrome itself comes from the host's disk
  "$SRC_DIR/browser/worker-live.lisp"        # a LIVE second process: handles, (:invalidate h), a pipe in the poll
                                             #   (uses worker + shell + fb-browser's services + web-cdp's set-nonblocking)
  "$SRC_DIR/image/sandbox.lisp"              # Accept tries the definition in a child first (uses worker-live's wire)
  "$SRC_DIR/editor/repl.lisp"                # run-repl (uses line-editor)
  "$SRC_DIR/net/net.lisp"                    # interface ioctls + TCP REPL (uses repl + sb-bsd-sockets)
  "$SRC_DIR/net/dhcp.lisp"                   # DHCP client, the LEASE object, default route, netd renewals (uses net)
  "$SRC_DIR/net/dns.lisp"                    # stub resolver: resolve-host, TTL cache, /etc/resolv.conf (uses dhcp)
  "$SRC_DIR/net/sntp.lisp"                   # SNTP: clock drift, stepped through lol-rootd (uses dns)
  "$SRC_DIR/system/backlight.lisp"           # the panel's brightness through lol-rootd + the F6/F7 keys (uses sntp's sigqueue; tag #34)
  "$SRC_DIR/net/tls.lisp"                    # HTTPS crypto: the HOST's libssl, loaded at RUNTIME only
  "$SRC_DIR/net/http.lisp"                   # HTTP/1.1 client: http-request, chunked, redirects (uses dns + tls)
  "$SRC_DIR/net/wifi.lisp"                   # Wi-Fi: rfkill, the HOST's wpa_supplicant, its control socket (uses dhcp)
  "$SRC_DIR/net/net-views.lisp"              # the network as a subject: SuperL-n, the Spotter (uses shell + wifi)
  "$SRC_DIR/video/player.lisp"               # play a video with the HOST's mplayer, the screen lent (file:doc/screencast.org::#playback-host-s-player)
  "$SRC_DIR/files/pdf.lisp"                  # a PDF's pages (the host's pdftoppm in the container) and its text (doc/file-manager.org)
  "$SRC_DIR/video/damage-log.lisp"           # the screen as a log of rects: written while recording, replayed after (file:doc/screencast.org::#damage-log)
  "$SRC_DIR/video/recorder.lisp"             # screencasts: the canvas + the mic into the host's ffmpeg (doc/screencast.org)
  "$SRC_DIR/image/journal.lisp"              # every Accept appended to ~/.lol/journal/changes.lisp, replayed
                                             #   at boot, + the journal view (doc/session-persistence.org)
  "$SRC_DIR/image/file-out.lisp"             # write live edits back into the checkout's .lisp files (uses journal)
  "$SRC_DIR/browser/desk.lisp"               # the desk: tabs + Workspace text saved/restored (uses every subject)
  "$SRC_DIR/system/update.lisp"              # SuperL-q "Install the new build and restart": stage, lol-rootd, kexec
  "$SRC_DIR/files/git.lisp"                  # a git repository as a subject: status, diffs, history, commit (doc/git.org)
  "$SRC_DIR/image/libraries.lisp"            # third-party libraries at runtime: (quickload "x"), kept across boots, the view
  "$SRC_DIR/browser/lock.lisp"               # the stage screensaver, the screen lock (Debian password via lol-rootd), idle blanking
  "$SRC_DIR/system/power.lisp"               # suspend to idle (tag #35), the lid and power buttons, the battery running low
  "$SRC_DIR/system/supervisor.lisp"          # the menu loop + init-toplevel (entry)
)
ISO_ROOT="$MICRO/iso_root"
CPIO_OUT="$ISO_ROOT/initramfs.cpio"
BOOTX64="$ISO_ROOT/efi/boot/bootx64.efi"
BUILD_INFO="$ISO_ROOT/build-info"   # which build the pair is: read by update.lisp

GEN_INIT_CPIO="$KERNEL/usr/gen_init_cpio"
SBCL_RUNTIME="$SBCL/src/runtime/sbcl"
SBCL_CORE="$SBCL/output/sbcl.core"

OVMF_CODE="/usr/share/OVMF/OVMF_CODE_4M.fd"
OVMF_VARS="/usr/share/OVMF/OVMF_VARS_4M.fd"

# Paravirtual NIC for QEMU boots: user-mode (SLIRP) networking — no root, no host
# bridge. Gives the guest 10.0.2.15 / gateway 10.0.2.2 / DNS 10.0.2.3 in software,
# and forwards host port 4005 -> guest 4005 so a future Lisp TCP REPL is reachable
# from the host with `nc localhost 4005`. Needs kernel virtio-net (tag #21+).
# See file:doc/networking.org::#qemu-test-wiring. Shared by both the --interactive and --run QEMU lines.
# The fw_cfg blob is what switches the REPL ON: since tag #26 the guest serves it
# only when asked (net.lisp, NET-REPL-WANTED-P), and only QEMU has fw_cfg.
QEMU_NET=(-netdev "user,id=net0,hostfwd=tcp::4005-:4005" \
          -fw_cfg name=opt/lol/netrepl,string=1 \
          -device virtio-net-pci,netdev=net0)

# A stand-in for the laptop's disk, attached as virtio-blk when it exists:
# test-disk.img, made by ./tools/make-test-disk.sh with the SAME ext4 UUID as the
# host's root, so lol.conf finds it exactly as it finds the NVMe on the laptop.
# NEVER pass the real /dev/nvme0n1 to QEMU: the host has it mounted. LOL_TEST_DISK
# names another image; set it to "" to boot diskless. doc/storage.org.
LOL_TEST_DISK="${LOL_TEST_DISK-$MICRO/test-disk.img}"
QEMU_DISK=()
if [ -n "$LOL_TEST_DISK" ] && [ -f "$LOL_TEST_DISK" ]; then
  QEMU_DISK=(-drive "file=$LOL_TEST_DISK,format=raw,if=virtio")
fi

say()   { printf '\n\033[1;34m==> %s\033[0m\n' "$*"; }
usage() { sed -n '3,34p' "$0" | sed 's/^# \{0,1\}//'; }

# ---- argument parsing (flags combine) --------------------------------------
DO_KERNEL=0; DO_RUN=0; DO_INTERACTIVE=0; DO_INSTALL_HOST=0
for arg in "$@"; do
  case "$arg" in
    -k|--kernel)       DO_KERNEL=1 ;;
    -r|--run)          DO_RUN=1 ;;
    -i|--interactive)  DO_INTERACTIVE=1 ;;
    -H|--install-host) DO_INSTALL_HOST=1 ;;
    -h|--help)        usage; exit 0 ;;
    *) echo "unknown option: $arg" >&2; usage; exit 1 ;;
  esac
done
# --interactive and the headless --run are mutually exclusive (one screenshots
# and kills, the other hands you the window). If both are asked for, interactive
# wins — the foreground window is clearly what you wanted.
if [ "$DO_INTERACTIVE" -eq 1 ] && [ "$DO_RUN" -eq 1 ]; then
  echo "note: --interactive overrides --run (can't screenshot a window you're driving)." >&2
  DO_RUN=0
fi

# ---- preflight: make sure the tools/inputs exist ---------------------------
# the two external trees are symlinks materialized by ./deps.sh
for link in "$KERNEL:linux" "$SBCL:sbcl"; do
  path="${link%:*}"; name="${link#*:}"
  [ -e "$path" ] || { echo "ERROR: missing ./$name symlink (the $name source tree)." >&2
                      echo "       run  ./deps.sh  to fetch/link it — see README.org" >&2; exit 1; }
done
# A tree ./deps.sh has just fetched has no gen_init_cpio yet: the kernel build makes
# it, but the cpio is packed (3) before the kernel is built (4). It is one C file.
if [ ! -e "$GEN_INIT_CPIO" ] && [ -e "$GEN_INIT_CPIO.c" ]; then
  cc -O2 -o "$GEN_INIT_CPIO" "$GEN_INIT_CPIO.c"
fi
for f in "$GEN_INIT_CPIO" "$SBCL_RUNTIME" "$SBCL_CORE" \
         "$SRC_DIR/c/preinit.c" "$SRC_DIR/c/lol-ct.c" "$REGISTRY_SRC" "${LISP_SOURCES[@]}" \
         "$INITRAMFS_DIR/initramfs.sbcl.list"; do
  [ -e "$f" ] || { echo "ERROR: missing required input: $f" >&2; exit 1; }
done
command -v musl-gcc >/dev/null || { echo "ERROR: musl-gcc not found (apt install musl-tools)" >&2; exit 1; }

# ---- 1. the C preinit (musl static, a few KB) ------------------------------
say "Building preinit (musl static C)"
musl-gcc -static -O2 -s -o "$BUILD_DIR/preinit" "$SRC_DIR/c/preinit.c"

# ---- 1b. lol-ct, the container helper (musl static, like preinit) ----------
# Runs a command inside the host's own Debian, in user+mount+pid+uts namespaces
# (file:doc/containers.org::#s-c). C for the same reason preinit is C, and a separate
# program because unshare(CLONE_NEWUSER) refuses a multithreaded caller — which
# our Lisp PID 1 is.
say "Building lol-ct (musl static C)"
musl-gcc -static -O2 -s -o "$BUILD_DIR/lol-ct" "$SRC_DIR/c/lol-ct.c"

# ---- 2. the SBCL image with the supervisor baked in ------------------------
say "Building lisp-init (SBCL save-lisp-and-die)"
BUILD_LISP="$(mktemp /tmp/build-sup.XXXXXX.lisp)"
trap 'rm -f "$BUILD_LISP"' EXIT
# Bake the sb-bsd-sockets contrib INTO the frozen heap: require it here (loaded
# from $SBCL_HOME's contrib fasls), and save-lisp-and-die freezes it in — so the
# running image has sockets with no fasl/SBCL_HOME needed at runtime. net.lisp
# references the package at load time, so this must come first.
: > "$BUILD_LISP"
printf '(require :sb-bsd-sockets)\n' >> "$BUILD_LISP"
# sb-introspect (who-calls &c) is frozen in the same way; registry.lisp's SENDERS
# wrapper references its package, so require it before loading registry.lisp.
printf '(require :sb-introspect)\n' >> "$BUILD_LISP"
printf '(load "%s")\n' "$REGISTRY_SRC" >> "$BUILD_LISP"   # defines load-recording
# Third-party libraries (doc/libraries.org): Quicklisp from the checkout's
# sources/quicklisp/ (./deps.sh quicklisp), the systems libraries.lisp names, loaded
# BEFORE our modules so a module may use them. No Quicklisp: a warning, not a failure.
printf '(load-recording "%s")\n' "$SRC_DIR/image/quicklisp.lisp" >> "$BUILD_LISP"
printf '%s\n' '(if (quicklisp-installed-p) (load-baked-libraries) (format t "~&WARNING: no Quicklisp in ~a - libraries.lisp not baked (./deps.sh quicklisp)~%%" (quicklisp-home)))' >> "$BUILD_LISP"
# ONE compilation unit around every module: a call to a function defined in a later
# file (or further down the same one) is not reported file by file — about 350
# lines of STYLE-WARNINGs that hid the real ones — but once, at the end, and only
# if it is STILL undefined there. So the build's last "compilation unit finished"
# block, if any, lists names that do not exist in the image: worth reading.
printf '(with-compilation-unit ()\n' >> "$BUILD_LISP"
for src in "${LISP_SOURCES[@]}"; do            # then record+load each module, in order
  printf '  (load-recording "%s")\n' "$src" >> "$BUILD_LISP"
done
printf ')\n' >> "$BUILD_LISP"
# The image has no zoneinfo; local time = UTC + one offset, taken from the build
# host (= the laptop the image boots on). Fixed: it does not follow DST
# (doc/systray.org).
printf '(set-utc-offset "%s")\n' "$(date +%z)" >> "$BUILD_LISP"
# Which build this is, baked into the heap: the git revision (+dirty when the tree had
# uncommitted changes) and the UTC time. Every journal record carries the stamp of
# the image that wrote it; replay runs a record freely only under the SAME stamp, and
# shows one from any other build as "pending" (journal.lisp, doc/session-persistence.org).
BUILD_REV="$(git -C "$MICRO" rev-parse --short HEAD 2>/dev/null || echo norev)"
[ -n "$(git -C "$MICRO" status --porcelain 2>/dev/null)" ] && BUILD_REV="$BUILD_REV+dirty"
BUILD_STAMP="$BUILD_REV $(date -u +%Y-%m-%dT%H:%M:%SZ)"
printf '(setf *build-stamp* "%s")\n' "$BUILD_STAMP" >> "$BUILD_LISP"
# Where this checkout is: the environment looks for the NEXT build here
# (iso_root/, update.lisp: SuperL-q "Install the new build and restart").
printf '(setf *build-root* "%s/")\n' "$MICRO" >> "$BUILD_LISP"
cat >> "$BUILD_LISP" <<LISP
(sb-ext:save-lisp-and-die "$BUILD_DIR/lisp-init"
  :executable t :toplevel #'init-toplevel)
LISP
# --no-userinit --no-sysinit so a personal ~/.sbclrc (quicklisp) can't interfere.
# SBCL_HOME points at the built tree's contrib fasls so (require :sb-bsd-sockets)
# resolves at build time (it is frozen into the image, so runtime needs neither).
SBCL_HOME="$SBCL/obj/sbcl-home" "$SBCL_RUNTIME" --core "$SBCL_CORE" \
                --no-userinit --no-sysinit \
                --non-interactive --load "$BUILD_LISP"

# ---- 2a. libstbi.so: stb_image for JPEG/PSD/HDR previews (doc/previews.org) --
# The one native library the previews use: a 47 KB shared object around the
# public-domain stb_image.h, linked against nothing but libc + libm (which the
# cpio already ships). lol.image loads it lazily from /usr/lib/lol/; without it,
# every pure-Lisp format still decodes and JPEG says why it cannot.
say "Building libstbi.so (stb_image shim)"
"$SRC_DIR/c/build-stbi.sh" "$BUILD_DIR"

# ---- 2a'. the outline font: a monospace TrueType file from THIS host ---------
# The environment draws text with a pure-Lisp TrueType rasteriser (src/graphics/ttf.lisp,
# doc/fonts.org), so it needs a .ttf — and the build host has plenty. Like firmware,
# the font is someone else's work and is never committed: it is copied from the host
# into the (gitignored) build/mono.ttf and from there into the cpio at
# /usr/share/lol/mono.ttf. LOL_FONT=/path/to/font.ttf chooses one; the default is
# Cascadia Mono NF (Debian's fonts-cascadia-code; SIL OFL — README.org): Cascadia
# Mono with the Nerd Font icons built in, the face the host's kitty uses. Else DejaVu
# Sans Mono (Bitstream Vera licence), else whatever fontconfig calls "monospace".
# Our reader ignores a variable font's variation tables (Cascadia's weight axis) and
# draws its default instance, Regular. No TrueType file at all is not fatal: an
# EMPTY mono.ttf ships, the image fails to parse it and falls back to the committed
# Cozette bitmap.
FONT_OUT="$BUILD_DIR/mono.ttf"
if [ -z "${LOL_FONT:-}" ]; then
  for cand in /usr/share/fonts/truetype/cascadia-code/CascadiaMonoNF.ttf \
              /usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf \
              "$(fc-match -f '%{file}' monospace 2>/dev/null || true)"; do
    case "$cand" in *.ttf|*.TTF) [ -f "$cand" ] && { LOL_FONT="$cand"; break; } ;; esac
  done
fi
if [ -n "${LOL_FONT:-}" ] && [ -f "$LOL_FONT" ]; then
  cp "$LOL_FONT" "$FONT_OUT"
  say "font: $LOL_FONT"
else
  : > "$FONT_OUT"
  say "font: no TrueType file found (set LOL_FONT) — the image will use the Cozette bitmap"
fi

# ---- 2a''. the symbols font: what the outline font lacks --------------------
# Programs in the terminal print Nerd Font icons (eza --icons, starship): codepoints
# in the Private Use Area that a plain font (DejaVu) has no glyph for — Cascadia Mono
# NF has them, so this matters when LOL_FONT names another font. The
# environment asks a FALLBACK face for any character its font lacks (doc/fonts.org, "Fallback faces"),
# so ship one, from the host like the font above, at /usr/share/lol/symbols.ttf.
# LOL_SYMBOL_FONT=/path/to/font.ttf chooses it (=none ships nothing); the default is
# Symbols Nerd Font Mono (MIT — kitty bundles it, outside fontconfig's dirs), else
# whatever fontconfig says covers U+E5FF (eza's folder icon), a "Symbols" face first.
SYMBOL_OUT="$BUILD_DIR/symbols.ttf"
if [ -z "${LOL_SYMBOL_FONT:-}" ]; then
  old_ifs=$IFS; IFS=$'\n'              # font file names may hold spaces
  for cand in /usr/lib/kitty/fonts/SymbolsNerdFontMono-Regular.ttf \
              /usr/share/fonts/truetype/nerd-fonts/SymbolsNerdFontMono-Regular.ttf \
              $( (fc-list ':charset=e5ff' file 2>/dev/null || true) | sed 's/: *$//' \
                 | awk '{print (tolower($0) ~ /symbols/ ? 0 : 1) "\t" $0}' | sort | cut -f2 ); do
    case "$cand" in *.ttf|*.TTF) [ -f "$cand" ] && { LOL_SYMBOL_FONT="$cand"; break; } ;; esac
  done
  IFS=$old_ifs
fi
if [ -n "${LOL_SYMBOL_FONT:-}" ] && [ "$LOL_SYMBOL_FONT" != none ] && [ -f "$LOL_SYMBOL_FONT" ]; then
  cp "$LOL_SYMBOL_FONT" "$SYMBOL_OUT"
  say "symbols font: $LOL_SYMBOL_FONT"
else
  : > "$SYMBOL_OUT"
  say "symbols font: none (set LOL_SYMBOL_FONT) — icons will draw as boxes"
fi

# ---- 2b. /etc/lol.conf: who preinit becomes, which disk it mounts ----------
# The build host IS the laptop the image boots on, so take both from here: the
# user running the build, and the UUID of the filesystem that holds $HOME (the
# laptop's ext4 root). preinit reads it; lol.user= / lol.disk= on the kernel
# cmdline override it. LOL_USER / LOL_DISK override it at build time
# (LOL_DISK=none builds an image that never touches a disk). doc/storage.org.
LOL_USER="${LOL_USER:-$(id -un)}"
LOL_DISK="${LOL_DISK:-UUID=$(findmnt -no UUID -T "$HOME" 2>/dev/null || true)}"
# Inside one of the environment's containers (doc/containers.org) findmnt cannot
# answer: /home is the bare /dev/nvme0n1p2 there, with no /dev/disk/by-uuid and no
# udev to name it, and the block device is root's to read. The host's own
# /etc/fstab (the container's /etc is an overlay over it) still says which
# filesystem the host mounts at the longest mount point holding $HOME — the same
# filesystem preinit must find. Without this, a build from the environment's
# terminal baked disk=none: an image that never mounts the laptop's disk.
if [ "$LOL_DISK" = "UUID=" ] && [ -r /etc/fstab ]; then
  FSTAB_UUID="$(awk -v home="$HOME" '
      $1 ~ /^UUID=/ && $2 ~ /^\// {
        mp = $2
        if ((mp == "/" || index(home "/", mp "/") == 1) && length(mp) > best) {
          best = length(mp); u = substr($1, 6) } }
      END { if (u != "") print u }' /etc/fstab)"
  [ -n "$FSTAB_UUID" ] && LOL_DISK="UUID=$FSTAB_UUID"
fi
[ "$LOL_DISK" = "UUID=" ] && LOL_DISK=none
printf '# generated by build.sh — see doc/storage.org\nuser=%s\ndisk=%s\n' \
  "$LOL_USER" "$LOL_DISK" > "$BUILD_DIR/lol.conf"
say "lol.conf: user=$LOL_USER disk=$LOL_DISK"

# ---- 2c. Wi-Fi firmware, copied from the HOST — never committed -------------
# The driver (iwlwifi, built in since tag #26) loads the card's firmware from
# /lib/firmware the moment it probes; the kernel's firmware loader waits for the
# initramfs to be unpacked first (drivers/base/firmware_loader/main.c,
# wait_for_initramfs), so files in the cpio are found with no user helper
# (CONFIG_FW_LOADER_USER_HELPER is off). The files are Intel's binary blobs:
# redistributable, but we keep this repo source-only and MIT, so they are read
# from the build host's /lib/firmware at pack time and go into the cpio only —
# exactly like the kernel itself (file:doc/networking.org::#wi-fi, README licensing table).
#
# CARD-KEYED: one table entry per card. LOL_WIFI_CARD=auto picks it from the build
# host's PCI ids (the host IS the laptop); LOL_WIFI_FIRMWARE=0 leaves Wi-Fi out.
#   ax201  Intel Wi-Fi 6 AX201 (CNVi, "Qu" MAC + "Hr" radio; PCI 8086:34f0 and its
#          siblings in pcie/drv.c). The kernel asks for exactly ONE API version:
#          IWL_22000_UCODE_API_MIN = MAX in cfg/22000.c, read from ./linux below,
#          in one of three silicon steppings (Qu-b0, Qu-c0, QuZ-a0) decided at
#          probe time from a chip register — so all three go in (~1.4 MB each).
#          No .pnvm: that is for AX210 and later.
# The regulatory database (which channels/powers are legal where) must be the
# UPSTREAM-signed one: CFG80211_REQUIRE_SIGNED_REGDB + USE_KERNEL_REGDB_KEYS trust
# only the keys in linux/net/wireless/certs/ (sforshee, wens). Debian's default
# regulatory.db is re-signed by Debian (benh@debian.org) and would be rejected;
# its regulatory.db-upstream twin is signed by wens. Checked with
# `openssl pkcs7 -inform DER -print` on both .p7s files.
LOL_WIFI_FIRMWARE="${LOL_WIFI_FIRMWARE:-1}"
LOL_WIFI_CARD="${LOL_WIFI_CARD:-auto}"
HOST_FIRMWARE="${LOL_HOST_FIRMWARE:-/lib/firmware}"
FW_LIST="$BUILD_DIR/firmware.list"          # generated, gitignored
: > "$FW_LIST"
if [ "$LOL_WIFI_CARD" = auto ]; then
  LOL_WIFI_CARD=none
  for d in /sys/bus/pci/devices/*; do
    [ "$(cat "$d/vendor" 2>/dev/null)" = 0x8086 ] || continue
    case "$(cat "$d/device" 2>/dev/null)" in
      0x34f0|0x02f0|0x06f0|0x3df0|0x4df0|0x43f0|0xa0f0) LOL_WIFI_CARD=ax201 ;;
    esac
  done
fi
if [ "$LOL_WIFI_FIRMWARE" != 0 ] && [ "$LOL_WIFI_CARD" != none ]; then
  FW_FILES=()
  case "$LOL_WIFI_CARD" in
    ax201)
      API=$(awk '/define IWL_22000_UCODE_API_MAX/ {print $3}' \
                "$KERNEL/drivers/net/wireless/intel/iwlwifi/cfg/22000.c")
      for pre in iwlwifi-Qu-b0-hr-b0 iwlwifi-Qu-c0-hr-b0 iwlwifi-QuZ-a0-hr-b0; do
        FW_FILES+=("$pre-$API.ucode:$pre-$API.ucode")
      done ;;
    *) echo "WARNING: no firmware table entry for LOL_WIFI_CARD=$LOL_WIFI_CARD" >&2 ;;
  esac
  if [ -e "$HOST_FIRMWARE/regulatory.db-upstream" ]; then
    FW_FILES+=("regulatory.db-upstream:regulatory.db" "regulatory.db.p7s-upstream:regulatory.db.p7s")
  else
    FW_FILES+=("regulatory.db:regulatory.db" "regulatory.db.p7s:regulatory.db.p7s")
  fi
  printf 'dir /lib 0755 0 0\ndir /lib/firmware 0755 0 0\n' >> "$FW_LIST"
  n=0
  for pair in "${FW_FILES[@]}"; do
    src="${pair%%:*}"; dst="${pair##*:}"
    real="$(readlink -f "$HOST_FIRMWARE/$src" 2>/dev/null || true)"   # Debian links into intel/iwlwifi/
    if [ -n "$real" ] && [ -r "$real" ]; then
      printf 'file /lib/firmware/%s %s 0644 0 0\n' "$dst" "$real" >> "$FW_LIST"
      n=$((n + 1))
    else
      echo "WARNING: Wi-Fi firmware $HOST_FIRMWARE/$src not found (apt install firmware-iwlwifi wireless-regdb)" >&2
    fi
  done
  say "Wi-Fi firmware: card=$LOL_WIFI_CARD, $n file(s) from $HOST_FIRMWARE"
else
  say "Wi-Fi firmware: none (LOL_WIFI_FIRMWARE=$LOL_WIFI_FIRMWARE, card=$LOL_WIFI_CARD)"
fi

# ---- 3. pack the initramfs cpio (no root needed) ---------------------------
# Run from $MICRO so the *relative* source paths in initramfs.sbcl.list
# (build/preinit, …) resolve against the project root — keeps the list
# free of any machine-specific absolute path. The firmware fragment (2c) is
# appended: its paths are the build host's own /lib/firmware, by nature.
say "Packing initramfs.cpio (gen_init_cpio)"
CPIO_LIST="$(mktemp /tmp/initramfs-list.XXXXXX)"
cat "$INITRAMFS_DIR/initramfs.sbcl.list" "$FW_LIST" > "$CPIO_LIST"
# build-info (written last, below) says the pair is whole; a build that stops
# midway must not leave the old one vouching for a half-written cpio
rm -f "$BUILD_INFO"
( cd "$MICRO" && "$GEN_INIT_CPIO" "$CPIO_LIST" > "$CPIO_OUT" )
rm -f "$CPIO_LIST"

# ---- 4. (optional) rebuild the kernel and refresh BOOTX64.EFI --------------
if [ "$DO_KERNEL" -eq 1 ]; then
  say "Rebuilding kernel (make bzImage)"
  make -C "$KERNEL" -j"$(nproc)" bzImage
  cp "$KERNEL/arch/x86/boot/bzImage" "$BOOTX64"
fi

# ---- 4a. build-info: this pair is whole, and which build it is ---------------
# One READable plist, written only now that both files are final. The environment
# reads it (update.lisp) to offer "Install the new build and restart" when it
# differs from the one installed in /boot/lisp, and checks the two sizes before
# it asks lol-rootd to install the pair (doc/sbcl-init.org, "Updating from
# inside").
printf '(:stamp "%s" :bzimage %s :initramfs %s)\n' "$BUILD_STAMP" \
  "$(stat -c%s "$BOOTX64")" "$(stat -c%s "$CPIO_OUT")" > "$BUILD_INFO"

# ---- summary ---------------------------------------------------------------
say "Build done"
printf '  %-28s %s bytes\n' "preinit"        "$(stat -c%s "$BUILD_DIR/preinit")"
printf '  %-28s %s bytes\n' "lol-ct"         "$(stat -c%s "$BUILD_DIR/lol-ct")"
printf '  %-28s %s bytes\n' "lisp-init"      "$(stat -c%s "$BUILD_DIR/lisp-init")"
printf '  %-28s %s bytes\n' "initramfs.cpio" "$(stat -c%s "$CPIO_OUT")"
printf '  %-28s %s bytes\n' "bootx64.efi"    "$(stat -c%s "$BOOTX64")"
[ "$DO_KERNEL" -eq 0 ] && echo "  (kernel NOT rebuilt — pass --kernel if you changed kernel config)"

# ---- 4b. (optional) install into the HOST's /boot for its GRUB -------------
# The same two files the USB stick carries, but read by the host's GRUB from
# its own ext4 /boot. GRUB's `initrd` command hands the cpio to the EFI stub
# through the LINUX_EFI_INITRD_MEDIA_GUID device path, which the stub tries
# BEFORE the built-in `initrd=initramfs.cpio` — so that cmdline entry is simply
# never consulted here (linux/drivers/firmware/efi/libstub/efi-stub-helper.c,
# efi_load_initrd). `cmp` first, so an unchanged file needs no sudo at all.
if [ "$DO_INSTALL_HOST" -eq 1 ] && [ -n "${LOL_CONTAINER:-}" ]; then
  # In the environment's terminal there is no sudo to be had (setuid is off in a
  # container, file:doc/containers.org::#can-can-t-change) and the host's /boot is read-only. lol-rootd installs the pair instead,
  # asked by the environment itself — so the step is a menu entry, not a command.
  say "Inside the environment (container '$LOL_CONTAINER'): nothing to copy from here"
  echo "  SuperL-q -> \"Install the new build and restart\" installs it into /boot/lisp"
  echo "  and restarts into it (doc/sbcl-init.org, \"Updating from inside\")."
elif [ "$DO_INSTALL_HOST" -eq 1 ]; then
  HOST_DIR=/boot/lisp
  say "Installing into $HOST_DIR (host GRUB entry)"
  [ -d "$HOST_DIR" ] || sudo mkdir -p "$HOST_DIR"
  # build-info too: the environment compares it with the checkout's to tell
  # whether a newer build is waiting
  for pair in "$BOOTX64:bzImage" "$CPIO_OUT:initramfs.cpio" "$BUILD_INFO:build-info"; do
    src="${pair%%:*}"; dst="$HOST_DIR/${pair##*:}"
    if cmp -s "$src" "$dst"; then
      echo "  $dst  unchanged"
    else
      sudo cp "$src" "$dst" && echo "  $dst  updated"
    fi
  done
  grep -qs '/boot/lisp/bzImage' /boot/grub/grub.cfg \
    || echo "  note: no GRUB entry yet — see doc/micro-distro.org, \"Booting from the host's GRUB\"."
fi

# ---- 5a. (optional) boot it INTERACTIVELY in a QEMU window -----------------
# Foreground, visible window, no screenshot/kill. The window IS the console
# (tty0); type the menu choices there. The terminal you launched from shows the
# serial log + the QEMU monitor (toggle with Ctrl-A C; quit monitor with 'quit').
if [ "$DO_INTERACTIVE" -eq 1 ]; then
  DISPLAY_BACKEND="${QEMU_DISPLAY:-gtk}"
  # QEMU_ZOOM=fit lets the guest framebuffer SCALE to the window (gtk only): drag the
  # window bigger and everything magnifies pixels. Rarely needed now: the environment's
  # own font resizes with SuperL-= / SuperL-- / SuperL-0 (doc/fonts.org); QEMU's
  # gtk window keeps Ctrl-+ / Ctrl-- for its own zoom.
  DISPLAY_OPT="$DISPLAY_BACKEND"
  if [ "${QEMU_ZOOM:-}" = "fit" ] || [ "${QEMU_ZOOM:-}" = "on" ]; then
    if [ "$DISPLAY_BACKEND" = "gtk" ]; then
      DISPLAY_OPT="gtk,zoom-to-fit=on"
    else
      echo "note: QEMU_ZOOM=fit needs the gtk backend; sdl scales via its own window resize." >&2
    fi
  fi
  VARS="$BUILD_DIR/ovmf_vars_test.fd"

  [ -e "$OVMF_CODE" ] || { echo "ERROR: OVMF not found: $OVMF_CODE (apt install ovmf)" >&2; exit 1; }
  # gtk/sdl need a graphical session; warn early instead of a cryptic QEMU abort.
  case "$DISPLAY_BACKEND" in
    gtk|sdl)
      if [ -z "${DISPLAY:-}" ] && [ -z "${WAYLAND_DISPLAY:-}" ]; then
        echo "WARNING: no \$DISPLAY/\$WAYLAND_DISPLAY — the '$DISPLAY_BACKEND' window may fail to open." >&2
        echo "         Run this on a graphical session, or set QEMU_DISPLAY (gtk|sdl)." >&2
      fi ;;
  esac

  say "Booting in QEMU ($DISPLAY_BACKEND window) — pick 's) shut down' to exit"
  cp "$OVMF_VARS" "$VARS"                 # fresh writable NVRAM

  # Foreground (no '&'): the script blocks here until QEMU exits. -no-reboot
  # makes the menu's power-off actually quit QEMU (RB_POWER_OFF -> exit).
  qemu-system-x86_64 -machine q35,accel=kvm:tcg -m 2048 -smp "${QEMU_SMP:-4}" \
    -drive if=pflash,format=raw,readonly=on,file="$OVMF_CODE" \
    -drive if=pflash,format=raw,file="$VARS" \
    -drive file=fat:rw:"$ISO_ROOT",format=raw,if=ide \
    "${QEMU_NET[@]}" \
    "${QEMU_DISK[@]}" \
    -serial mon:stdio -display "$DISPLAY_OPT" -no-reboot
  exit 0
fi

# ---- 5b. (optional) boot it HEADLESS in QEMU and grab a screenshot ----------
if [ "$DO_RUN" -eq 1 ]; then
  WAIT="${QEMU_WAIT:-50}"
  VARS="$BUILD_DIR/ovmf_vars_test.fd"
  SERIAL="$BUILD_DIR/serial.log"
  SHOT_PPM="$BUILD_DIR/screen.ppm"; SHOT_PNG="$BUILD_DIR/screen.png"
  QMP="/tmp/micro-qmp.sock"

  [ -e "$OVMF_CODE" ] || { echo "ERROR: OVMF not found: $OVMF_CODE (apt install ovmf)" >&2; exit 1; }
  say "Booting in QEMU (OVMF, headless) — screenshot after ${WAIT}s"
  cp "$OVMF_VARS" "$VARS"                 # fresh writable NVRAM
  : > "$SERIAL"; rm -f "$SHOT_PPM" "$SHOT_PNG"

  qemu-system-x86_64 -machine q35,accel=kvm:tcg -m 2048 -smp "${QEMU_SMP:-4}" \
    -drive if=pflash,format=raw,readonly=on,file="$OVMF_CODE" \
    -drive if=pflash,format=raw,file="$VARS" \
    -drive file=fat:rw:"$ISO_ROOT",format=raw,if=ide \
    "${QEMU_NET[@]}" \
    "${QEMU_DISK[@]}" \
    -serial file:"$SERIAL" -display none -no-reboot \
    -qmp unix:"$QMP",server,nowait 2>/tmp/micro-qemu.err &
  QPID=$!
  sleep "$WAIT"

  # Screenshot + PNG, both in Lisp (tools/screenshot.lisp -> qmp.lisp +
  # png.lisp). This used to be two blocks of embedded Python leaning on zlib, which
  # made python3 a hard dependency of a Lisp project for the sake of one conversion.
  SBCL_HOME="$SBCL/obj/sbcl-home" "$SBCL_RUNTIME" --core "$SBCL_CORE" \
      --script "$MICRO/tools/screenshot.lisp" \
      "$QMP" "$SHOT_PPM" "$SHOT_PNG" || true
  kill "$QPID" 2>/dev/null || true

  echo "  serial markers:"
  grep -aE 'Unpacking initramfs|Freeing initrd|Run /init|supervisor|worker' "$SERIAL" \
       | head -8 | sed 's/^/    /' || true
fi

cat <<'TIP'

Next:
  Live window  :  add -display gtk to the qemu line (drop -display none) to watch it boot
  Refresh USB  :  sudo cp iso_root/efi/boot/bootx64.efi  /mnt/EFI/BOOT/BOOTX64.EFI
                  sudo cp iso_root/initramfs.cpio         /mnt/initramfs.cpio
  Host GRUB    :  ./build.sh --install-host   (then pick the entry at boot)
  From inside  :  SuperL-q -> "Install the new build and restart" (doc/sbcl-init.org)
TIP
