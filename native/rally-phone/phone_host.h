/* phone_host.h: what Rally (Racket) needs of a small native library on iOS and Android.   An experiment; DRAFT 4, 2026-12-31
 *
 * The hosts of macOS, Linux and Windows are Racket and stay so (Marc, 2026-12-31). On a phone the system owns the process's main thread and asks
 * questions there that it wants answered at once, so something native has to stand there. This is that, and no more: it says what happened,
 * shows what it is given, and answers the input method from a copy. All else, from fingers to layout to popups, is Racket's: a backend in
 * rally/private/host/phone/, which makes Rally's host events of these.
 *
 * The rules
 *  1. TWO THREADS. The library runs on the system's main thread; Racket calls from one thread of its own.
 *  2. NO CALLBACK into Racket, ever. Events go into a ring, and one file descriptor becomes readable.
 *  3. NO CALL WAITS for the system's thread, but ph_wait_resumed, whose work that is. A command is copied and queued, and returns. What Racket wants to
 *     know, it was told.
 *  4. NOTHING IS SHARED but a frame's pixels, between ph_frame_begin and ph_present. All else is copied, and no side frees the other's memory.
 *  5. THERE IS ONE SURFACE, the program's. A second window, a dialog of Rally's or a menu is drawn in it by Racket.
 *  6. THE LIBRARY LIVES AS LONG AS THE PROCESS, and so does Racket, which can start only once in one. What the system ends and makes anew in it (Android's
 *     activity, iOS's scene, the surface) comes and goes under both: the library keeps the last of each command that sets something, and does it again
 *     for the new one. The program's own main starts Racket. The library has no link to it, so a program in C can try the library alone.
 *  7. A STATE, a frame and a look take the older one of their kind out of the ring and go to its end, so they overtake nothing. In a ring that is long, a
 *     move takes in the last one of its pointer, never across another event than a move. The ring never drops a DOWN, an UP, a CANCEL,
 *     a key, an edit, an answer or a change of life; for those it grows.
 *  8. It GROWS AT THE END. Every struct begins with its size. A reader skips kinds it does not know and takes missing fields as 0.
 *  9. Lengths are points as double. Text is UTF-8 with a length in bytes, not ended by 0; places in a text are counted in Unicode code points,
 *     as Racket counts. Times are ms of the system's monotonic clock.
 */
#ifndef RALLY_PHONE_HOST_H
#define RALLY_PHONE_HOST_H
#include <stdint.h>
#ifdef __cplusplus
extern "C" {
#endif

#define PH_VERSION 1
typedef struct { double x, y, w, h; } ph_rect;
typedef struct { double left, top, right, bottom; } ph_insets;
typedef struct { uint32_t from, bytes; } ph_span;               /* in an event: bytes after the event's own struct, in the same record */

/* ---- who starts what ---------------------------------------------------------------------------------------------------------------
 * iOS: the program's main starts Racket's thread and then calls ph_run, which is UIApplicationMain and does not return.
 * Android: the activity's class loads this library and then the program's, once in a process, in its static part. The first onCreate calls the program's
 * start, which starts Racket's thread; an activity that comes later finds it running. There ph_run is not called, and returns -1. */
int ph_run(int argc, char **argv);

/* ---- the whole library ------------------------------------------------------------------------------------------------------------ */

uint32_t ph_version(void);
/* Ready while the ring holds an event: to be polled for reading. The library is there before Racket starts, and the first events wait in the ring. */
int ph_wait_descriptor(void);
/* Copies whole records, oldest first, into `into`, and makes the descriptor unready once the ring is empty. -> the bytes copied; 0: none;
 * -n: the first alone takes n bytes. Each begins with a ph_event and takes its .bytes, a multiple of 8. */
int64_t ph_take_events(void *into, uint32_t room);

/* ---- events ----------------------------------------------------------------------------------------------------------------------- */

typedef struct {
  uint32_t bytes;       /* of the record: this, the struct of its kind, and the texts its spans point to */
  uint16_t kind;        /* enum ph_kind */
  uint16_t joined;      /* how many events the ring made this one of: only moves, wheels, frames, looks and states are joined */
  double time;          /* when it happened */
} ph_event;

enum ph_kind {
  PH_POINTER = 1, PH_WHEEL, PH_KEY, PH_EDIT, PH_BACK,     /* input; the ring never loses one */
  PH_STATE = 16, PH_FRAME, PH_LIFE, PH_MEMORY_LOW, PH_LOOK,
  PH_ACCESS_START = 32, PH_ACCESS_ACTION, PH_ACCESS_STOP,
  PH_ANSWER = 48, PH_NEWS,
  PH_FAULT = 127        /* something the library could not do: a span with the words, for the log */
};

enum ph_mods { PH_SHIFT = 1, PH_CONTROL = 2, PH_ALT = 4, PH_META = 8 };
/* CANCEL: the system took a pointer that was down for itself. It comes in place of UP. */
enum ph_pointer_type { PH_DOWN = 1, PH_MOVE, PH_UP, PH_LEAVE, PH_CANCEL };
enum ph_device { PH_MOUSE = 1, PH_TOUCH, PH_PEN };
typedef struct {
  ph_event e;
  uint8_t type, device, button /* 0 none 1 left 2 middle 3 right */, clicks;
  uint32_t pointer;               /* from 0; a finger keeps its number until UP or CANCEL */
  uint32_t mods;
  float pressure;                 /* 0 to 1; below 0: not measured */
  float tilt_x, tilt_y;           /* a pen's, in degrees */
  double x, y;
  ph_span history;                /* the moves this one was joined of, oldest first: triples of double, time x y */
} ph_pointer_event;

enum ph_phase { PH_NO_PHASE, PH_BEGAN, PH_CHANGED, PH_ENDED, PH_MOMENTUM, PH_MOMENTUM_ENDED, PH_CANCELLED };
/* A mouse or a trackpad at a tablet. */
typedef struct { ph_event e; uint32_t mods; uint32_t phase; double x, y, dx, dy /* points */; uint32_t notches /* bit 0: by whole notches */, reserved; } ph_wheel_event;
typedef struct {
  ph_event e;
  uint8_t down, repeat, location /* 0 1 left 2 right 3 keypad */, handled_by_ime;
  uint32_t mods;
  uint32_t physical;              /* the key's place: USB HID usage (page 7) */
  uint32_t named;                 /* enum ph_named, or 0 for a key that types */
  uint32_t types, unshifted;      /* code points: what it types with these mods, and without Shift; or 0 */
} ph_key_event;
enum ph_named {
  PH_K_RETURN = 1, PH_K_TAB, PH_K_BACKSPACE, PH_K_DELETE, PH_K_INSERT, PH_K_ESCAPE, PH_K_LEFT, PH_K_RIGHT, PH_K_UP, PH_K_DOWN, PH_K_HOME, PH_K_END,
  PH_K_PAGE_UP, PH_K_PAGE_DOWN, PH_K_MENU, PH_K_SPACE, PH_K_F1 = 64 /* and on to F24 */
};

/* ---- text input: the library has a copy of what the input method may ask -------------------------------------------------------------
 * An input method asks on the system's thread and wants the answer at once. So Rally gives the text around the caret ahead (ph_text_state),
 * and the library answers from that. What the input method changes, the library changes in its copy and tells as a PH_EDIT that names the
 * state it was made on. Rally makes the edit in the document and sends the state that came of it, which has the edit's number as `seen`.
 * Places in an edit count in the document of the state `made_on`, with all edits after that state's `seen` made in it, up to the one before this.
 * Until that comes the library goes on with its own copy; an older state than its newest edit does not undo what was typed.
 * Where Rally refuses or changes the edit, its state wins once `seen` has reached the edit. */
enum ph_text_kind { PH_TEXT_PLAIN, PH_TEXT_MULTILINE, PH_TEXT_MAIL, PH_TEXT_ADDRESS /* web */, PH_TEXT_NUMBER, PH_TEXT_DECIMAL, PH_TEXT_PHONE, PH_TEXT_SEARCH,
                    PH_TEXT_PASSWORD, PH_TEXT_NEW_PASSWORD, PH_TEXT_CODE /* one-time */, PH_TEXT_NAME };
enum ph_text_flags { PH_NO_CORRECTION = 1, PH_NO_CAPITALS = 2, PH_CAPITAL_WORDS = 4, PH_READ_ONLY = 8, PH_RIGHT_TO_LEFT = 16 };
enum ph_return_key { PH_RETURN_PLAIN, PH_RETURN_DONE, PH_RETURN_NEXT, PH_RETURN_GO, PH_RETURN_SEARCH, PH_RETURN_SEND };
typedef struct {
  uint32_t size;
  uint32_t field;                 /* another number for another field: a composition does not go along */
  uint64_t revision;              /* one more with each state */
  uint64_t seen;                  /* the newest PH_EDIT that this has taken in; 0: none */
  uint64_t before;                /* how many code points of the document come before `text` */
  uint64_t after;                 /* and how many come after it; 0: it ends the document */
  uint32_t text_bytes;            /* of the text, a paragraph or so round the selection */
  uint32_t place_count;
  uint32_t anchor, head;          /* the selection, within text */
  uint32_t mark_from, mark_to;    /* what is being composed; equal: nothing */
  uint32_t kind, flags, return_key;
  uint32_t reserved;
  ph_rect caret;                  /* on the surface */
  ph_rect field_box;
} ph_text_state_t;
/* All three are copied before it returns. state NULL: nothing that takes text has the focus; the keyboard goes. places: the box of each code point of text,
 * place_count of them, or NULL; for candidate windows and loupes. */
void ph_text_state(const ph_text_state_t *state, const void *text, const ph_rect *places);
void ph_show_keyboard(int on);          /* the one on the screen; the focus does not change */
typedef struct {
  ph_event e;
  uint64_t number;                /* of this edit, from 1 */
  uint64_t made_on;               /* the state's revision */
  uint64_t from, to;              /* what is replaced, counted in the document */
  ph_span text;
  uint64_t anchor, head, mark_from, mark_to;    /* afterwards, in the document */
  uint32_t field, action;         /* action: 0, or 1 + enum ph_return_key when that key was pressed */
} ph_edit_event;

/* ---- the surface ------------------------------------------------------------------------------------------------------------------ */

enum ph_state_flags { PH_IS_ACTIVE = 1 /* hears keys */, PH_HAS_SURFACE = 2, PH_KEYBOARD_UP = 4 };
typedef struct {
  uint32_t size, flags;
  uint64_t number;                /* one more with each change */
  double w, h, scale;
  ph_insets safe;                 /* camera, round corners, the system's bars */
  ph_insets gestures;             /* where the system takes a finger for itself */
  double keyboard;                /* how much of the bottom it covers; `safe` does not count it */
  double keyboard_ms;             /* how long its way there takes, so that the content can go along */
  double frame_ms;                /* between two frames of the display, which may change while the program runs */
  uint64_t surface;               /* another number for another surface: nothing that was shown on the one before is there */
} ph_state_t;
/* The newest that is known; the first is there before Racket runs. Copies at most state->size bytes. */
void ph_state(ph_state_t *state);
typedef struct { ph_event e; ph_state_t state; } ph_state_event;

/* ---- frames -----------------------------------------------------------------------------------------------------------------------
 * PH_FRAME comes once for each ph_request_frame, at the display's next tick, and only while there is a surface. After the surface was
 * gone (state without PH_HAS_SURFACE) nothing that was shown is kept: Rally paints all of it again. */
void ph_request_frame(void);
typedef struct { ph_event e; double shown_at; /* when a frame that is presented now will be seen */ } ph_frame_event;
/* begin gives memory for wide x high premultiplied pixels, which is Rally's until ph_present or ph_frame_cancel. NULL: there is no surface, or the program is
 * in the background. A begin ends one that was left open. present copies: the system asks for the last frame again when Rally draws nothing, and a new surface
 * of the same size gets it at once. A frame of another size than the surface's, as after a turn, is shown from the top left, unscaled, until the next.
 * On iOS begin opens an autorelease pool on Racket's thread, and present and cancel drain it. The three are called from one thread of the system's. */
enum ph_order { PH_BGRA, PH_RGBA };
typedef struct {
  uint32_t size, stride;
  uint32_t kept;                  /* 1: the memory holds what was presented last */
  uint32_t order;                 /* enum ph_order: what the surface takes without a change. The memory is to be filled so */
} ph_frame_t;
void *ph_frame_begin(uint32_t wide, uint32_t high, ph_frame_t *frame);
void ph_present(const ph_rect *damage, uint32_t count);         /* damage in points; NULL: all */
void ph_frame_cancel(void);                                     /* what was shown stays */

/* ---- the program ------------------------------------------------------------------------------------------------------------------ */
/* BACKGROUND is the last that is sure to come: what must be kept is saved then, and ph_life_done says so, or the system waits its time out. */
enum ph_life { PH_ACTIVE = 1, PH_INACTIVE, PH_BACKGROUND, PH_ENDING };
typedef struct { ph_event e; uint32_t life; uint32_t reserved; double ms; /* how long the program has */ } ph_life_event;
void ph_life_done(void);
/* Waits, in the background, until the program is ACTIVE or INACTIVE again; at once where it is. For Racket's thread after a collection, bound as blocking and
 * with no memory that moves. */
void ph_wait_resumed(void);
typedef struct {
  uint32_t size, dark, high_contrast, reduced_motion, reduced_transparency, right_to_left;
  uint32_t accent;                /* 0xAARRGGBB, or 0 */
  uint32_t reserved;
  double text_scale, double_click_ms, double_click_points, caret_blink_ms;
} ph_look_t;
void ph_look(ph_look_t *look);
/* Android's Back. The system wants to know ahead whether the program would take it, since it shows where Back leads before the finger lifts. So Rally says
 * so whenever that changes; while it is on, Back is a PH_BACK. ph_leave puts the program away as the system would, for a Back that found nothing to close. */
void ph_take_back(int on);
void ph_leave(void);

/* ---- questions: dialogs, the clipboard, notifications and all other services ------------------------------------------------------------
 * One call and one answer for all of them, so that a new service is no new function. `what` names it ("dialog.open", "clipboard.read"); both
 * sides' bytes are described in README.md. PH_ANSWER has the same token. What a service tells unasked is a PH_NEWS. An answer over 256 KB is a file's path, and
 * its `in_file` is 1: the file is Rally's to delete. */
void ph_ask(uint64_t token, const char *what, uint32_t what_bytes, const void *data, uint32_t bytes);
void ph_ask_no_more(uint64_t token);                      /* takes a dialog away; no answer has to be waited for */
enum ph_outcome { PH_DONE = 1, PH_DISMISSED, PH_NOT_HERE /* this system has no such thing */, PH_NOT_ALLOWED, PH_FAILED };
typedef struct { ph_event e; uint64_t token; uint32_t outcome, in_file; ph_span what, data; } ph_answer_event;

/* ---- accessibility: accesskit_ios and accesskit_android, which want the system's thread ------------------------------------------ */
void ph_access_tree(const void *update, uint32_t bytes);        /* rally-accesskit's form; only after PH_ACCESS_START, then the whole tree */
typedef struct { ph_event e; uint64_t node; uint32_t action, reserved; double number; ph_span text; } ph_access_event;

#ifdef __cplusplus
}
#endif
#endif
