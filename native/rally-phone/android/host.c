/* Android's half of the library: what rally.phone.RallyActivity hears, as events; the surface, the display's ticks, and what Racket asked for.
 * All of it runs on the activity's thread but half_show and half_wake, which Racket's thread calls. */
#include "../core.h"
#include <android/choreographer.h>
#include <android/looper.h>
#include <android/native_window_jni.h>
#include <fcntl.h>
#include <jni.h>
#include <pthread.h>
#include <stdlib.h>
#include <unistd.h>

static JavaVM *vm;
static jobject activity;                        /* the one there is now, a global reference, or NULL */
static jmethodID on_commands;
static ph_state_t now = {.scale = 1, .frame_ms = 1000.0 / 60};

/* ---- the surface: `held` is for the pointer, so that Android may take the window away as soon as nobody copies to it ---- */
static pthread_mutex_t held = PTHREAD_MUTEX_INITIALIZER;
static ANativeWindow *window;
static double window_scale = 1;                 /* now.scale, for Racket's thread */
static int fresh;                               /* nothing was shown on this window yet */

static inline uint32_t swapped(uint32_t v) { return (v & 0xFF00FF00u) | ((v & 0xFF) << 16) | ((v >> 16) & 0xFF); }    /* BGRA to RGBA */
static int within(int v, int most) { return v < 0 ? 0 : v > most ? most : v; }
void half_show(const uint8_t *pixels, uint32_t wide, uint32_t high, uint32_t stride, const ph_rect *damage, uint32_t count) {
  pthread_mutex_lock(&held);
  if (window && (!damage || count || fresh)) {
    ARect dirty = {0, 0, (int)wide, (int)high};
    if (damage && !fresh) {
      double x0 = 1e9, y0 = 1e9, x1 = 0, y1 = 0;
      for (uint32_t i = 0; i < count; i++) {
        if (damage[i].x < x0) x0 = damage[i].x;
        if (damage[i].y < y0) y0 = damage[i].y;
        if (damage[i].x + damage[i].w > x1) x1 = damage[i].x + damage[i].w;
        if (damage[i].y + damage[i].h > y1) y1 = damage[i].y + damage[i].h;
      }
      dirty = (ARect){within(x0 * window_scale, wide), within(y0 * window_scale, high), within(x1 * window_scale + 1, wide), within(y1 * window_scale + 1, high)};
    }
    ANativeWindow_Buffer b;
    if (!ANativeWindow_lock(window, &b, &dirty)) {                  /* it makes dirty larger where the buffer needs more */
      int right = within(within(dirty.right, wide), b.width), bottom = within(within(dirty.bottom, high), b.height);
      int left = within(dirty.left, right);
      for (int y = within(dirty.top, bottom); y < bottom; y++) {
        const uint32_t *from = (const uint32_t *)(const void *)(pixels + (size_t)stride * y);
        uint32_t *to = (uint32_t *)b.bits + (size_t)b.stride * y;
        for (int x = left; x < right; x++) to[x] = swapped(from[x]);
      }
      ANativeWindow_unlockAndPost(window);
      fresh = 0;
    }
  }
  pthread_mutex_unlock(&held);
}

/* ---- Racket's wishes, on this thread: a pipe that its looper watches ---- */
static int bell[2] = {-1, -1};
static int ticking;
void half_wake(void) { ssize_t r = write(bell[1], "", 1); (void)r; }
static void tick(int64_t ns, void *d) {
  (void)d;
  ticking = 0;
  core_frame(ns / 1e6 + now.frame_ms);
}
static int do_commands(int fd, int events, void *d) {
  (void)events; (void)d;
  char b[16];
  while (read(fd, b, sizeof b) > 0) {}
  uint32_t c = core_commands(), kind, flags;
  if (c & HALF_FRAME && !ticking) { ticking = 1; AChoreographer_postFrameCallback64(AChoreographer_getInstance(), tick, NULL); }
  if (c & ~HALF_FRAME && activity) {
    JNIEnv *e = NULL;
    (*vm)->GetEnv(vm, (void **)&e, JNI_VERSION_1_6);
    int field = core_text_field(&kind, &flags);
    (*e)->CallVoidMethod(e, activity, on_commands, (jint)c, (jboolean)core_wants_keyboard(), (jboolean)core_takes_back(), (jint)field, (jint)kind);
    if ((*e)->ExceptionCheck(e)) { (*e)->ExceptionDescribe(e); (*e)->ExceptionClear(e); }
  }
  return 1;
}
int ph_run(int argc, char **argv) { (void)argc; (void)argv; return -1; }

/* ---- what the activity hears ---- */
#define JAVA(name) JNIEXPORT void JNICALL Java_rally_phone_RallyActivity_##name
JNIEXPORT jint JNICALL JNI_OnLoad(JavaVM *v, void *r) { (void)r; vm = v; return JNI_VERSION_1_6; }
JAVA(attach)(JNIEnv *e, jobject self) {
  if (activity) (*e)->DeleteGlobalRef(e, activity);
  activity = (*e)->NewGlobalRef(e, self);
  on_commands = (*e)->GetMethodID(e, (*e)->GetObjectClass(e, self), "onCommands", "(IZZII)V");
  if (bell[0] < 0) {                                            /* one main thread and one looper for the process */
    if (pipe(bell)) abort();
    for (int i = 0; i < 2; i++) fcntl(bell[i], F_SETFL, O_NONBLOCK);
    ALooper_addFd(ALooper_forThread(), bell[0], ALOOPER_POLL_CALLBACK, ALOOPER_EVENT_INPUT, do_commands, NULL);
  } else {                                                      /* what was set for the one before */
    ph_take_back(core_takes_back());
    ph_show_keyboard(core_wants_keyboard());
  }
}
JAVA(detach)(JNIEnv *e, jobject self, jboolean finishing) {
  if (activity && (*e)->IsSameObject(e, activity, self)) { (*e)->DeleteGlobalRef(e, activity); activity = NULL; }
  if (finishing) core_life(PH_ENDING, 0);
}
JAVA(surface)(JNIEnv *e, jobject self, jobject s) {
  (void)self;
  pthread_mutex_lock(&held);
  if (window) ANativeWindow_release(window);
  window = s ? ANativeWindow_fromSurface(e, s) : NULL;
  if (window) ANativeWindow_setBuffersGeometry(window, 0, 0, WINDOW_FORMAT_RGBA_8888);
  fresh = 1;
  pthread_mutex_unlock(&held);
  now.flags = s ? now.flags | PH_HAS_SURFACE : now.flags & ~PH_HAS_SURFACE;
  if (s) { now.surface++; core_show_again(); }
  core_set_state(&now);
}
/* in pixels: the surface's size, the system's insets, the keyboard's height, and where the system hears gestures */
JAVA(state)(JNIEnv *e, jobject self, jfloat density, jint w, jint h, jintArray insets, jboolean active, jfloat rate) {
  (void)self;
  jint i[9] = {0};
  (*e)->GetIntArrayRegion(e, insets, 0, 9, i);
  double d = density;
  now.scale = d; now.w = w / d; now.h = h / d;
  now.safe = (ph_insets){i[0] / d, i[1] / d, i[2] / d, i[3] / d};
  now.keyboard = i[4] / d;
  now.gestures = (ph_insets){i[5] / d, i[6] / d, i[7] / d, i[8] / d};
  now.flags = (now.flags & PH_HAS_SURFACE) | (active ? PH_IS_ACTIVE : 0) | (i[4] ? PH_KEYBOARD_UP : 0);
  if (rate > 0) now.frame_ms = 1000.0 / rate;
  pthread_mutex_lock(&held); window_scale = d; pthread_mutex_unlock(&held);
  core_set_state(&now);
}
JAVA(pointer)(JNIEnv *e, jobject self, jint type, jint device, jint button, jint clicks, jint id, jint mods, jfloat pressure, jfloat x, jfloat y, jlong ms) {
  (void)e; (void)self;
  ph_pointer_event p = {.e = {.kind = PH_POINTER, .time = ms}, .type = type, .device = device, .button = button, .clicks = clicks, .pointer = id, .mods = mods,
                        .pressure = pressure, .x = x / now.scale, .y = y / now.scale};
  core_post(&p.e, sizeof p, NULL, 0);
}
JAVA(wheel)(JNIEnv *e, jobject self, jint mods, jfloat x, jfloat y, jfloat dx, jfloat dy, jlong ms) {
  (void)e; (void)self;
  ph_wheel_event p = {.e = {.kind = PH_WHEEL, .time = ms}, .mods = mods, .x = x / now.scale, .y = y / now.scale, .dx = dx, .dy = dy, .notches = 1};
  core_post(&p.e, sizeof p, NULL, 0);
}
JAVA(key)(JNIEnv *e, jobject self, jboolean down, jboolean repeat, jint mods, jint named, jint types, jint unshifted, jlong ms) {
  (void)e; (void)self;
  ph_key_event k = {.e = {.kind = PH_KEY, .time = ms}, .down = down, .repeat = repeat, .mods = mods, .named = named, .types = types, .unshifted = unshifted};
  core_post(&k.e, sizeof k, NULL, 0);
}
/* The text comes as UTF-8 made by Java: JNI's own form differs beyond the first 65,536 characters. chars: its code points */
JAVA(edit)(JNIEnv *e, jobject self, jbyteArray utf8, jint chars, jboolean composing, jint action) {
  (void)self;
  static uint64_t number;
  jsize n = (*e)->GetArrayLength(e, utf8);
  jbyte *b = (*e)->GetByteArrayElements(e, utf8, NULL);
  uint32_t kind, flags;
  ph_edit_event t = {.e = {.kind = PH_EDIT, .time = core_now()}, .number = ++number, .text = {0, n}, .anchor = chars, .head = chars,
                     .mark_to = composing ? chars : 0, .field = core_text_field(&kind, &flags), .action = action};
  core_post(&t.e, sizeof t, b, n);
  (*e)->ReleaseByteArrayElements(e, utf8, b, JNI_ABORT);
}
static void plain(uint16_t kind) { ph_event b = {.kind = kind, .time = core_now()}; core_post(&b, sizeof b, NULL, 0); }
JAVA(back)(JNIEnv *e, jobject self) { (void)e; (void)self; plain(PH_BACK); }
JAVA(memoryLow)(JNIEnv *e, jobject self) { (void)e; (void)self; plain(PH_MEMORY_LOW); }
JAVA(life)(JNIEnv *e, jobject self, jint life, jint ms) { (void)e; (void)self; core_life(life, ms); }
JAVA(look)(JNIEnv *e, jobject self, jboolean dark, jfloat text, jboolean calm, jboolean rtl, jint accent) {
  (void)e; (void)self;
  ph_look_t l = {.dark = dark, .text_scale = text, .reduced_motion = calm, .right_to_left = rtl, .accent = accent, .double_click_ms = 300, .double_click_points = 24, .caret_blink_ms = 500};
  core_set_look(&l);
}
