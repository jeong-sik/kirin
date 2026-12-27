/* A disk that hangs, or fails, when a program closes a file. The other tests make a disk hang
   with a pipe, but nobody ever waits who closes one.

   This is the [close] of the whole test program: the linker looks here before it looks in the
   library of C. */

#include <errno.h>
#include <pthread.h>
#include <stdlib.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <unistd.h>
#include <caml/mlvalues.h>

/* The type [disk] of test_slow_close.ml. */
enum { ANSWERS, HANGS, FAILS };

static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t changed = PTHREAD_COND_INITIALIZER;
static int disk = ANSWERS;
static struct stat file; /* the one that is on this disk */
static int waiting = 0;  /* calls */

static int is_there(int fd)
{
  struct stat this;
  return disk != ANSWERS && fstat(fd, &this) == 0
    && this.st_dev == file.st_dev && this.st_ino == file.st_ino;
}

int close(int fd)
{
  int fails = 0;
  pthread_mutex_lock(&lock);
  if (is_there(fd)) {
    waiting++;
    while (disk == HANGS) pthread_cond_wait(&changed, &lock);
    waiting--;
    fails = disk == FAILS;
  }
  pthread_mutex_unlock(&lock);
  if (syscall(SYS_close, fd) != 0) return -1;
  if (fails) {
    errno = EIO;
    return -1;
  }
  return 0;
}

CAMLprim value slow_close_from_now_on(value new_disk, value path)
{
  pthread_mutex_lock(&lock);
  disk = Int_val(new_disk);
  if (stat(String_val(path), &file) != 0) abort();
  pthread_cond_broadcast(&changed);
  pthread_mutex_unlock(&lock);
  return Val_unit;
}

CAMLprim value slow_close_waiting(value unit)
{
  int calls;
  (void) unit;
  pthread_mutex_lock(&lock);
  calls = waiting;
  pthread_mutex_unlock(&lock);
  return Val_int(calls);
}
