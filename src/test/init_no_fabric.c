/* -*- C -*-
 *
 * This file is part of the Sandia OpenSHMEM software package. For license
 * information, see the LICENSE file in the top level directory of the
 * distribution.
 */

/* Regression test for the OFI transport: when SHMEM_OFI_FABRIC or
 * SHMEM_OFI_DOMAIN selects no fabric, shmem_init() must fail through the
 * normal "Transport init failed" error path (diagnostic, then abort()). It
 * used to carry on with a NULL fi_info and die with SIGSEGV.
 *
 * shmem_init() aborts on failure, so the checks run it in a child process:
 * this program re-executes itself with --init and looks at how the child
 * ended. The child is a single-PE job and needs no launcher. If a plain
 * single-PE init does not work in this environment, the test is skipped.
 */

#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <unistd.h>

#include <shmem.h>

#define EXIT_SKIP 77        /* automake: test skipped */
#define CHILD_TIMEOUT_SEC 120

static char out[1 << 16];

/* Run "<self> --init" with env (NULL-terminated list of NAME=value strings)
 * set, after clearing the variables that select a fabric. The child's stdout
 * and stderr are captured in out. Returns the wait status, or -1. */
static int run_child(char *self, const char *const *env)
{
    int fds[2], status = -1;
    size_t len = 0;
    ssize_t n;
    pid_t pid;
    char *args[] = { self, (char *) "--init", NULL };

    out[0] = '\0';
    if (pipe(fds) != 0) {
        perror("pipe");
        return -1;
    }

    pid = fork();
    if (pid < 0) {
        perror("fork");
        return -1;
    }

    if (pid == 0) {
        struct rlimit no_core = { 0, 0 };
        const char *clear[] = { "SHMEM_OFI_FABRIC", "SHMEM_OFI_DOMAIN",
                                "SMA_OFI_FABRIC", "SMA_OFI_DOMAIN", NULL };

        for (int i = 0; clear[i] != NULL; i++)
            unsetenv(clear[i]);
        for (int i = 0; env != NULL && env[i] != NULL; i++)
            putenv((char *) env[i]);

        /* An expected abort() should not leave core files behind */
        setrlimit(RLIMIT_CORE, &no_core);
        alarm(CHILD_TIMEOUT_SEC);

        close(fds[0]);
        dup2(fds[1], STDOUT_FILENO);
        dup2(fds[1], STDERR_FILENO);
        close(fds[1]);
        execvp(args[0], args);
        _exit(127);
    }

    close(fds[1]);
    while ((n = read(fds[0], out + len, sizeof(out) - 1 - len)) != 0) {
        if (n < 0) {
            perror("read");
            break;
        }
        len += (size_t) n;
        if (len == sizeof(out) - 1) {
            char drain[4096];
            while (read(fds[0], drain, sizeof(drain)) > 0)
                ;
            break;
        }
    }
    out[len] = '\0';
    close(fds[0]);

    if (waitpid(pid, &status, 0) != pid)
        status = -1;
    return status;
}

static int check_failed_init(char *self, const char *label,
                             const char *const *env)
{
    int status = run_child(self, env);
    char problem[128] = "";

    if (status == -1) {
        snprintf(problem, sizeof(problem), "could not run the child process");
    } else if (WIFSIGNALED(status) && WTERMSIG(status) != SIGABRT) {
        snprintf(problem, sizeof(problem), "shmem_init() was killed by signal %d%s",
                 WTERMSIG(status), WTERMSIG(status) == SIGSEGV ? " (SIGSEGV)" : "");
    } else if (WIFEXITED(status) && WEXITSTATUS(status) == 0) {
        snprintf(problem, sizeof(problem),
                 "shmem_init() succeeded although no fabric matches");
    } else if (strstr(out, "no valid fabric") == NULL) {
        snprintf(problem, sizeof(problem), "no \"no valid fabric\" diagnostic in the output");
    } else if (strstr(out, "Transport init failed") == NULL) {
        snprintf(problem, sizeof(problem),
                 "shmem_init() did not fail through the \"Transport init failed\" path");
    }

    if (problem[0] != '\0') {
        printf("FAIL %s: %s\n--- child output ---\n%s--- end of child output ---\n",
               label, problem, out);
        return 1;
    }

    printf("PASS %s\n", label);
    return 0;
}

int main(int argc, char *argv[])
{
    const char *const no_fabric[]  = { "SHMEM_OFI_FABRIC=sos-no-such-fabric", NULL };
    const char *const no_domain[]  = { "SHMEM_OFI_DOMAIN=sos-no-such-domain", NULL };
    const char *const no_multirail[] = { "SHMEM_OFI_FABRIC=sos-no-such-fabric",
                                         "SHMEM_OFI_DISABLE_MULTIRAIL=1", NULL };
    int status, failures = 0;

    if (argc == 2 && strcmp(argv[1], "--init") == 0) {
        shmem_init();
        shmem_finalize();
        return 0;
    }

    /* Control: without a fabric selector, a single-PE init has to work */
    status = run_child(argv[0], NULL);
    if (status == -1 || !WIFEXITED(status) || WEXITSTATUS(status) != 0) {
        printf("SKIP: a single-PE shmem_init() without a launcher does not work here\n");
        printf("--- child output ---\n%s--- end of child output ---\n", out);
        return EXIT_SKIP;
    }

    failures += check_failed_init(argv[0], "SHMEM_OFI_FABRIC matches nothing", no_fabric);
    failures += check_failed_init(argv[0], "SHMEM_OFI_DOMAIN matches nothing", no_domain);
    failures += check_failed_init(argv[0], "SHMEM_OFI_FABRIC matches nothing, multirail disabled",
                                  no_multirail);

    return failures == 0 ? EXIT_SUCCESS : EXIT_FAILURE;
}
