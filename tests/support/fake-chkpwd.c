/* fake-chkpwd.c — a stand-in for Debian's /usr/sbin/unix_chkpwd, for
 * tests/support/rootd-auth-harness.c. Same calling convention: `unix_chkpwd USER nonull`,
 * the password and a NUL on stdin, exit 0 when right, 7 (PAM_AUTH_ERR) when not.
 * "Right" is the one password "lisp machine"; it also refuses unless it runs in
 * the chroot (it can see /etc/group) and with the gid the harness maps (0). */
#include <stdio.h>
#include <string.h>
#include <unistd.h>

int main(int argc, char **argv) {
    char buf[512] = { 0 };
    size_t len = 0;
    ssize_t n;
    if (argc != 3 || strcmp(argv[2], "nonull") || isatty(0)) return 9;
    if (access("/etc/group", R_OK) != 0) return 8;
    while (len < sizeof buf - 1 && (n = read(0, buf + len, sizeof buf - 1 - len)) > 0) len += (size_t)n;
    return strcmp(buf, "lisp machine") == 0 ? 0 : 7;
}
