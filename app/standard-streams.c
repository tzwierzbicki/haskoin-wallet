/*
 * The three standard streams of hw, made sure of before the runtime of GHC
 * starts.
 *
 * The program that starts hw can close its input, its output or its error
 * output: a shell does so with <&-, >&- or 2>&-. The runtime of GHC then
 * takes the free numbers 0, 1 or 2 for files of its own as it starts, its
 * timer first. hw read its answers from that timer, or waited to write its
 * output there, and never ended.
 *
 * So this constructor runs before the runtime starts, and opens /dev/null on
 * each of the three numbers that is closed. A closed input is then an empty
 * one, and what goes to a closed output is lost, as with /dev/null. ssh does
 * the same (sanitise_stdfd), and POSIX lets a system do it at each exec. A
 * refusal to start was turned down: it has nowhere to go when the error
 * output is closed, and a command that asks nothing ran with its input
 * closed.
 *
 * It is linked into the program hw, not into the library: a linker takes an
 * object of an archive only for a name that another object uses, and no
 * object names a constructor.
 */
#include <fcntl.h>
#include <unistd.h>

__attribute__((constructor)) static void open_closed_standard_streams(void)
{
  /* open and dup take the lowest free number: 0, 1 and 2 in turn while they
     are closed. A number above 2 means all three are open: it is closed
     again. When /dev/null cannot be opened, nothing changes. */
  int fd = open("/dev/null", O_RDWR);
  while (fd >= 0 && fd < 2)
    fd = dup(fd);
  if (fd > 2)
    close(fd);
}
