/* What the systems' halves of the library (android/host.c, stand-in.c for the tests) share, and what each gives core.c. */
#ifndef RALLY_PHONE_CORE_H
#define RALLY_PHONE_CORE_H
#include "phone_host.h"
#include <stddef.h>

/* Any thread. e: a whole event of a kind; tail: the bytes its spans point to, from the end of its struct. .bytes and .joined are set here. */
void core_post(ph_event *e, uint32_t size, const void *tail, uint32_t tail_bytes);
/* The system's thread. The number is counted here. */
void core_set_state(const ph_state_t *state);
void core_set_look(const ph_look_t *look);
void core_life(uint32_t life, double ms);
void core_frame(double shown_at);                        /* the display's tick: answers a request for a frame, if there is one */
/* What was presented last, whole, for a system that lost it. False, and nothing called, when there is none or Rally is drawing: its present comes. */
int core_show_again(void);
double core_now(void);

/* Given by the system's half; called on Racket's thread, and none may wait for the system's. pixels: wide x high of BGRA, for the length of the call.
 * damage: in points, or NULL for all. */
void half_show(const uint8_t *pixels, uint32_t wide, uint32_t high, uint32_t stride, const ph_rect *damage, uint32_t count);
enum half_command { HALF_FRAME = 1, HALF_KEYBOARD = 2, HALF_TEXT = 4, HALF_BACK = 8, HALF_LEAVE = 16, HALF_LIFE_DONE = 32 };
void half_wake(void);                                    /* have core_commands called on the system's thread */
/* What was asked since the last time, as bits. The rest is read from here, the newest of each. */
uint32_t core_commands(void);
int core_wants_keyboard(void);
int core_takes_back(void);
int core_text_field(uint32_t *kind, uint32_t *flags);    /* the field's number, or 0 when nothing takes text */
#endif
