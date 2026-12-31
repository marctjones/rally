/* The part of the library that is the same on every system: the events, the newest state, the frame, and what Racket asked for.
 * Nothing here knows of a system. The rules are in phone_host.h. */
#include "core.h"
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

/* rally/private/host/phone/library.rkt and backend.rkt read and write these by their places */
#define AT(type, field, place) _Static_assert(offsetof(type, field) == place, #type "." #field " is elsewhere")
AT(ph_event, kind, 4); AT(ph_event, time, 8);
AT(ph_pointer_event, type, 16); AT(ph_pointer_event, pointer, 20); AT(ph_pointer_event, mods, 24); AT(ph_pointer_event, pressure, 28); AT(ph_pointer_event, x, 40);
AT(ph_wheel_event, mods, 16); AT(ph_wheel_event, x, 24); AT(ph_wheel_event, dy, 48);
AT(ph_key_event, down, 16); AT(ph_key_event, mods, 20); AT(ph_key_event, named, 28); AT(ph_key_event, unshifted, 36);
AT(ph_edit_event, text, 48); AT(ph_edit_event, mark_from, 72); AT(ph_edit_event, action, 92); _Static_assert(sizeof(ph_edit_event) == 96, "ph_edit_event");
AT(ph_state_t, w, 16); AT(ph_state_t, safe, 40); AT(ph_state_t, gestures, 72); AT(ph_state_t, keyboard, 104); AT(ph_state_t, frame_ms, 120);
_Static_assert(sizeof(ph_state_t) == 136, "ph_state_t"); AT(ph_state_event, state, 16);
AT(ph_look_t, accent, 24); AT(ph_look_t, text_scale, 32); _Static_assert(sizeof(ph_look_t) == 64, "ph_look_t");
AT(ph_text_state_t, revision, 8); AT(ph_text_state_t, kind, 64); AT(ph_text_state_t, caret, 80); _Static_assert(sizeof(ph_text_state_t) == 144, "ph_text_state_t");
AT(ph_life_event, life, 16); AT(ph_frame_t, kept, 8);

static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;        /* held for a few copies only, never while anything is called */

double core_now(void) { struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t); return t.tv_sec * 1e3 + t.tv_nsec / 1e6; }

/* ---- events: a list, oldest first ---- */
typedef struct node { struct node *next; ph_event e; } node;    /* e is the start of the record, which goes on behind it */
static node *first, **last = &first;
static uint32_t waiting;
enum { MANY = 256 };                                            /* from this many on, moves are joined */

static int wake[2] = {-1, -1};
static pthread_once_t once = PTHREAD_ONCE_INIT;
static void open_pipe(void) {
  if (pipe(wake)) abort();
  for (int i = 0; i < 2; i++) { fcntl(wake[i], F_SETFL, O_NONBLOCK); fcntl(wake[i], F_SETFD, FD_CLOEXEC); }
}
uint32_t ph_version(void) { return PH_VERSION; }
int ph_wait_descriptor(void) { pthread_once(&once, open_pipe); return wake[0]; }

/* a move that says all that `old` said */
static int joins(const ph_event *old, const ph_event *e) {
  if (old->kind != e->kind) return 0;
  if (e->kind == PH_POINTER) {
    const ph_pointer_event *a = (const void *)old, *b = (const void *)e;
    return a->type == PH_MOVE && b->type == PH_MOVE && a->pointer == b->pointer && a->device == b->device && a->mods == b->mods;
  }
  return 0;
}
static int only_moves(const node *n) {
  for (; n; n = n->next) if (n->e.kind != PH_POINTER || ((const ph_pointer_event *)(const void *)&n->e)->type != PH_MOVE) return 0;
  return 1;
}
static int newest_only(uint32_t kind) { return kind == PH_STATE || kind == PH_FRAME || kind == PH_LOOK; }

void core_post(ph_event *e, uint32_t size, const void *tail, uint32_t tail_bytes) {
  uint32_t bytes = (size + tail_bytes + 7) & ~7u;
  node *n = calloc(1, offsetof(node, e) + bytes);
  if (!n) abort();
  e->bytes = bytes; e->joined = 1;
  memcpy(&n->e, e, size);
  if (tail_bytes) memcpy((char *)&n->e + size, tail, tail_bytes);
  pthread_once(&once, open_pipe);
  pthread_mutex_lock(&lock);
  if (newest_only(e->kind) || waiting >= MANY) {
    for (node **p = &first; *p; p = &(*p)->next) {
      node *old = *p;
      if (newest_only(e->kind) ? old->e.kind == e->kind : joins(&old->e, e) && only_moves(old->next)) {
        n->e.joined = old->e.joined < 65535 ? old->e.joined + 1 : old->e.joined;
        *p = old->next;
        if (last == &old->next) last = p;
        free(old); waiting--;
        break;
      }
    }
  }
  int was_empty = !first;
  *last = n; last = &n->next; waiting++;
  if (was_empty) { ssize_t r = write(wake[1], "", 1); (void)r; }
  pthread_mutex_unlock(&lock);
}

int64_t ph_take_events(void *into, uint32_t room) {
  int64_t taken = 0;
  pthread_once(&once, open_pipe);
  pthread_mutex_lock(&lock);
  while (first && first->e.bytes <= room - taken) {
    node *n = first;
    memcpy((char *)into + taken, &n->e, n->e.bytes);
    taken += n->e.bytes;
    first = n->next; waiting--;
    if (!first) last = &first;
    free(n);
  }
  if (!first) { char b[16]; while (read(wake[0], b, sizeof b) > 0) {} }
  else if (!taken) taken = -(int64_t)first->e.bytes;
  pthread_mutex_unlock(&lock);
  return taken;
}

/* ---- what is known ---- */
static ph_state_t state = {.size = sizeof(ph_state_t), .scale = 1, .frame_ms = 1000.0 / 60};
static ph_look_t look = {.size = sizeof(ph_look_t), .text_scale = 1, .double_click_ms = 300, .double_click_points = 24, .caret_blink_ms = 500};

void core_set_state(const ph_state_t *s) {
  ph_state_event e = {.e = {.kind = PH_STATE, .time = core_now()}};
  pthread_mutex_lock(&lock);
  uint64_t number = state.number + 1;
  state = *s; state.size = sizeof state; state.number = number;
  e.state = state;
  pthread_mutex_unlock(&lock);
  core_post(&e.e, sizeof e, NULL, 0);
}
void ph_state(ph_state_t *s) {
  uint32_t size = s->size < sizeof state ? s->size : sizeof state;
  pthread_mutex_lock(&lock); memcpy(s, &state, size); pthread_mutex_unlock(&lock);
  s->size = size;
}
void core_set_look(const ph_look_t *l) {
  ph_event e = {.kind = PH_LOOK, .time = core_now()};
  pthread_mutex_lock(&lock); look = *l; look.size = sizeof look; pthread_mutex_unlock(&lock);
  core_post(&e, sizeof e, NULL, 0);
}
void ph_look(ph_look_t *l) {
  uint32_t size = l->size < sizeof look ? l->size : sizeof look;
  pthread_mutex_lock(&lock); memcpy(l, &look, size); pthread_mutex_unlock(&lock);
  l->size = size;
}
static pthread_mutex_t living = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t resumed = PTHREAD_COND_INITIALIZER;
static int away;
void core_life(uint32_t life, double ms) {
  pthread_mutex_lock(&living);
  away = life == PH_BACKGROUND;
  if (!away) pthread_cond_broadcast(&resumed);
  pthread_mutex_unlock(&living);
  ph_life_event e = {.e = {.kind = PH_LIFE, .time = core_now()}, .life = life, .ms = ms};
  core_post(&e.e, sizeof e, NULL, 0);
}

void ph_wait_resumed(void) {
  pthread_mutex_lock(&living);
  while (away) pthread_cond_wait(&resumed, &living);
  pthread_mutex_unlock(&living);
}

/* ---- what Racket asked for ---- */
static uint32_t commands;
static int keyboard, back, frame_wanted;
static uint32_t field, field_kind, field_flags;
static void command(uint32_t bit) {
  pthread_mutex_lock(&lock); int fresh = !commands; commands |= bit; pthread_mutex_unlock(&lock);
  if (fresh) half_wake();
}
uint32_t core_commands(void) {
  pthread_mutex_lock(&lock); uint32_t c = commands; commands = 0; pthread_mutex_unlock(&lock);
  return c;
}
#define READ(what) ({ pthread_mutex_lock(&lock); int v = (what); pthread_mutex_unlock(&lock); v; })
#define KEEP(set) do { pthread_mutex_lock(&lock); set; pthread_mutex_unlock(&lock); } while (0)
int core_wants_keyboard(void) { return READ(keyboard); }
int core_takes_back(void) { return READ(back); }
int core_text_field(uint32_t *kind, uint32_t *flags) { KEEP(*kind = field_kind; *flags = field_flags); return READ(field); }
void ph_show_keyboard(int on) { KEEP(keyboard = on); command(HALF_KEYBOARD); }
void ph_take_back(int on) { KEEP(back = on); command(HALF_BACK); }
void ph_leave(void) { command(HALF_LEAVE); }
void ph_life_done(void) { command(HALF_LIFE_DONE); }
/* So far only which field, and of what kind: what the input method may ask of the text comes with the text part (#971). */
void ph_text_state(const ph_text_state_t *t, const void *text, const ph_rect *places) {
  (void)text; (void)places;
  KEEP(field = t ? t->field : 0; field_kind = t ? t->kind : 0; field_flags = t ? t->flags : 0);
  command(HALF_TEXT);
}

/* ---- frames ---- */
void ph_request_frame(void) { KEEP(frame_wanted = 1); command(HALF_FRAME); }
void core_frame(double shown_at) {
  int wanted;
  KEEP(wanted = frame_wanted; frame_wanted = 0);
  if (wanted) {
    ph_frame_event e = {.e = {.kind = PH_FRAME, .time = core_now()}, .shown_at = shown_at};
    core_post(&e.e, sizeof e, NULL, 0);
  }
}

/* The frame's memory is the copy that the system is shown again. `showing` is held while it is read or changes its place; between begin and present
 * it is Rally's, and drawing says so. */
static pthread_mutex_t showing = PTHREAD_MUTEX_INITIALIZER;
static uint8_t *pixels;
static uint32_t frame_wide, frame_high;
static int drawing, shown, again;
void *ph_frame_begin(uint32_t wide, uint32_t high, ph_frame_t *f) {
  if (!wide || !high || wide > 32768 || high > 32768 || !(READ(state.flags) & PH_HAS_SURFACE)) return NULL;
  pthread_mutex_lock(&showing);
  f->kept = shown && wide == frame_wide && high == frame_high;
  if (!pixels || wide != frame_wide || high != frame_high) {
    free(pixels);
    pixels = calloc(high, wide * (size_t)4);
    frame_wide = wide; frame_high = high; shown = 0;
  }
  drawing = pixels != NULL;
  pthread_mutex_unlock(&showing);
  f->stride = wide * 4;
  f->order = PH_BGRA;
  return pixels;
}
void ph_present(const ph_rect *damage, uint32_t count) {
  pthread_mutex_lock(&showing);
  if (drawing) {
    int whole = !shown || again || !damage;
    drawing = again = 0; shown = 1;
    half_show(pixels, frame_wide, frame_high, frame_wide * 4, whole ? NULL : damage, whole ? 0 : count);
  }
  pthread_mutex_unlock(&showing);
}
/* What was drawn so far may be in the memory, so it is no longer what was shown. */
void ph_frame_cancel(void) { pthread_mutex_lock(&showing); if (drawing) drawing = shown = 0; pthread_mutex_unlock(&showing); }
int core_show_again(void) {
  pthread_mutex_lock(&showing);
  int can = shown && !drawing;
  if (can) half_show(pixels, frame_wide, frame_high, frame_wide * 4, NULL, 0);
  else again = 1;                                               /* the present that comes shows all */
  pthread_mutex_unlock(&showing);
  return can;
}

/* ---- services: none yet, and it says so ---- */
void ph_ask(uint64_t token, const char *what, uint32_t what_bytes, const void *data, uint32_t bytes) {
  (void)data; (void)bytes;
  ph_answer_event e = {.e = {.kind = PH_ANSWER, .time = core_now()}, .token = token, .outcome = PH_NOT_HERE, .what = {0, what_bytes}};
  core_post(&e.e, sizeof e, what, what_bytes);
}
void ph_ask_no_more(uint64_t token) { (void)token; }
void ph_access_tree(const void *update, uint32_t bytes) { (void)update; (void)bytes; }
