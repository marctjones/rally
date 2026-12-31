/* The trial app's own library: Racket, on a thread of its own, and the program that it runs. A program of Rally's for Android needs this much. */
#include <android/log.h>
#include <fcntl.h>
#include <jni.h>
#include <pthread.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>
#define BOOT_EXTERN extern
#define RACKET_API_EXTERN extern
#include "chezscheme.h"
#include "racketcsboot.h"
#include "racketcs.h"

#define TAG "RallyTrial"
static char files[512];            /* where the app's files are unpacked: boot/, collects/ and etc/ */

static void *map(const char *name, long *len) {
  char path[600];
  struct stat s;
  snprintf(path, sizeof path, "%s/boot/%s.boot", files, name);
  int fd = open(path, O_RDONLY);
  if (fd < 0 || fstat(fd, &s)) { __android_log_print(ANDROID_LOG_ERROR, TAG, "no %s", path); abort(); }
  *len = s.st_size;
  void *m = mmap(NULL, s.st_size, PROT_READ, MAP_PRIVATE, fd, 0);
  close(fd);
  return m;
}
/* what the program writes, line by line, goes to the system's log */
static void *to_log(void *from) {
  FILE *f = fdopen((int)(intptr_t)from, "r");
  char line[4000];
  while (f && fgets(line, sizeof line, f)) __android_log_write(ANDROID_LOG_INFO, TAG, line);
  return NULL;
}
static void *racket(void *none) {
  (void)none;
  char collects[600], etc[600];
  racket_boot_arguments_t a;
  memset(&a, 0, sizeof a);
  a.boot1_data = map("petite", &a.boot1_len);
  a.boot2_data = map("scheme", &a.boot2_len);
  a.boot3_data = map("racket", &a.boot3_len);
  snprintf(collects, sizeof collects, "%s/collects", files);
  snprintf(etc, sizeof etc, "%s/etc", files);
  a.exec_file = "rally-trial"; a.collects_dir = collects; a.config_dir = etc;
  racket_boot(&a);
  __android_log_write(ANDROID_LOG_INFO, TAG, "Racket is up");
  racket_namespace_require(Sstring_to_symbol("racket/base"));
  /* start.rkt catches what the program raises, and does not return: an error that leaves this call would end the process */
  racket_dynamic_require(Sstring_to_symbol("rally-trial/start"), Sfalse);
  return NULL;
}
JNIEXPORT void JNICALL Java_rally_phone_trial_TrialActivity_start(JNIEnv *e, jclass self, jstring dir, jstring tmp, jstring libs) {
  (void)self;
  const char *d = (*e)->GetStringUTFChars(e, dir, NULL), *t = (*e)->GetStringUTFChars(e, tmp, NULL), *l = (*e)->GetStringUTFChars(e, libs, NULL);
  char lib[600];
  snprintf(files, sizeof files, "%s", d);
  setenv("HOME", d, 1); setenv("TMPDIR", t, 1);
  setenv("RALLY_HOST", "phone", 1);                          /* this Racket calls Android linux */
  setenv("PLT_COMPILED_FILE_CHECK", "exists", 1);            /* unpacking gives the files times of its own */
  snprintf(lib, sizeof lib, "%s/librally_skia.so", l); setenv("RALLY_SKIA_LIB", lib, 1);
  snprintf(lib, sizeof lib, "%s/librally_phone.so", l); setenv("RALLY_PHONE_LIB", lib, 1);
  (*e)->ReleaseStringUTFChars(e, dir, d); (*e)->ReleaseStringUTFChars(e, tmp, t); (*e)->ReleaseStringUTFChars(e, libs, l);
  int out[2];
  if (!pipe(out)) {
    dup2(out[1], 1); dup2(out[1], 2);
    setvbuf(stdout, NULL, _IOLBF, 0);
    pthread_t p;
    pthread_create(&p, NULL, to_log, (void *)(intptr_t)out[0]);
  }
  pthread_attr_t at;
  pthread_t p;
  pthread_attr_init(&at);
  pthread_attr_setstacksize(&at, 64 << 20);
  pthread_create(&p, &at, racket, NULL);
}
