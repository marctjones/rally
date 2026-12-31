/* A phone with no phone, for the tests on Linux and macOS: core.c, and a system's half that a test plays. */
#include "core.h"
#include <stdlib.h>
#include <string.h>

static uint8_t *screen;                    /* what a person would see */
static uint32_t screen_wide, screen_high, shows, wholes;
void half_show(const uint8_t *p, uint32_t wide, uint32_t high, uint32_t stride, const ph_rect *damage, uint32_t count) {
  (void)count;
  if (wide != screen_wide || high != screen_high) { free(screen); screen = calloc(high, wide * (size_t)4); screen_wide = wide; screen_high = high; }
  memcpy(screen, p, (size_t)stride * high);
  shows++; if (!damage) wholes++;
}
void half_wake(void) {}

uint32_t test_commands(void) { return core_commands(); }
int test_keyboard(void) { return core_wants_keyboard(); }
uint32_t test_shows(void) { return shows; }
uint32_t test_wholes(void) { return wholes; }
uint32_t test_pixel(uint32_t x, uint32_t y) { uint32_t v = 0; if (x < screen_wide && y < screen_high) memcpy(&v, screen + 4 * (y * (size_t)screen_wide + x), 4); return v; }
void test_state(double w, double h, double scale, uint32_t flags, double top, double bottom, double keyboard) {
  ph_state_t s = {.flags = flags, .w = w, .h = h, .scale = scale, .safe = {0, top, 0, bottom}, .gestures = {16, 0, 16, 0}, .keyboard = keyboard, .frame_ms = 16, .surface = 1};
  core_set_state(&s);
}
void test_tick(void) { core_frame(core_now() + 16); }
int test_show_again(void) { return core_show_again(); }
void test_life(uint32_t life) { core_life(life, 1000); }
void test_touch(uint32_t type, uint32_t pointer, double x, double y, double time) {
  ph_pointer_event e = {.e = {.kind = PH_POINTER, .time = time}, .type = type, .device = PH_TOUCH, .button = 1, .clicks = 1, .pointer = pointer, .pressure = -1, .x = x, .y = y};
  core_post(&e.e, sizeof e, NULL, 0);
}
void test_key(int down, uint32_t named, uint32_t types, uint32_t mods) {
  ph_key_event e = {.e = {.kind = PH_KEY, .time = core_now()}, .down = down, .mods = mods, .named = named, .types = types, .unshifted = types};
  core_post(&e.e, sizeof e, NULL, 0);
}
/* composing: the text is not settled yet */
void test_edit(const char *text, int composing) {
  uint32_t n = strlen(text), chars = 0;
  for (const char *c = text; *c; c++) chars += (*c & 0xC0) != 0x80;
  ph_edit_event e = {.e = {.kind = PH_EDIT, .time = core_now()}, .text = {0, n}, .anchor = chars, .head = chars, .mark_to = composing ? chars : 0};
  core_post(&e.e, sizeof e, text, n);
}
void test_back(void) { ph_event e = {.kind = PH_BACK, .time = core_now()}; core_post(&e, sizeof e, NULL, 0); }
int ph_run(int argc, char **argv) { (void)argc; (void)argv; return -1; }
