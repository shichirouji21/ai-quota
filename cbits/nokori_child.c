/* Whether a child has terminated, without reaping it. */
#include <errno.h>
#include <signal.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>

/* 1: the child has exited or was killed and is not yet reaped;
   0: the child is still running (or only stopped);
  -1: no such child (already reaped or not ours). Never blocks. */
int nokori_child_terminated(pid_t pid)
{
    siginfo_t info;
    memset(&info, 0, sizeof info);
    if (waitid(P_PID, (id_t)pid, &info, WEXITED | WNOHANG | WNOWAIT) != 0)
        return -1;
    if (info.si_pid == 0)
        return 0;
    return (info.si_code == CLD_EXITED || info.si_code == CLD_KILLED || info.si_code == CLD_DUMPED) ? 1 : 0;
}
