# The phones' host: a small library, and a backend in Racket

An experiment; draft 4, 2026-12-31. `phone_host.h` is the interface. The hosts of macOS, Windows and Linux are Racket and stay so: this serves iOS and Android only.
Nothing here is released, and all of it may change.

## What is where

- **The library** (one source for each system, Objective-C on iOS, C with a little Java on Android) stands on the system's main thread. It puts events in a ring,
  shows frames, and answers the input method from a copy of the text around the caret. It decides nothing, and it has no link to Racket.
- **The program's own `main`** starts Racket, once, on a thread with a stack of 64 MB, sets `HOME` and `TMPDIR` before that, and sends what is written to the system's log.
  An error that nobody catches would end the process, so the call into Racket catches all.
- **The backend** `rally/private/host/phone/backend.rkt`, one for both systems, turns that into the `backend` of `host/native/backend.rkt`. The driver doesn't
  notice a difference, and `rally-tests/host-contract.rkt` applies.
- **Drawing** stays `native/rally-skia`. **Accessibility** is AccessKit's iOS and Android adapters, called from the library, since they want the system's thread.

## The backend's fields

| Field of `backend` | On a phone |
|---|---|
| `start!` `event-evt` `pump!` | `ph_wait_descriptor` as a semaphore, `ph_take_events` |
| `open-window` `window-close!` `window-to-front!` | The first window has the surface. A later one is a layer in it that Racket draws: a dialog as a sheet, another window full screen, the newest in front |
| `window-size` `window-scale` `window-metrics` | `ph_state`; changes come as `PH_STATE`, and give `host-resize` and `host-metrics-changed` |
| `window-request-frame!` `window-pixels!` `window-present!` | `ph_request_frame`, `ph_frame_begin`, `ph_present` |
| `window-set-input-enabled!` `window-set-input-rect!` | One `ph_text_state`. It needs the text around the caret, which "Redesign T2" makes the driver give; until then an empty text, which types but can't correct |
| `window-attach-accessibility!` | `PH_ACCESS_START`, `ph_access_tree` |
| `appearance` | `ph_look` |
| `choose-file!` `ask-choice!` and the services | `ph_ask` and `PH_ANSWER`. A chosen file is a document that the program may open for a time, copied to a path of its own at first |
| `window-placement` `window-resize!` `window-set-title!` `-edited!` `-file!` `-dark!` `-menu-bar!` `-cursor!` `-fullscreen!` `popups` | Nothing to do, or `#f`: menus stay in the window |
| `window-begin-drag!` `window-answer-drag!` | `#f` at first: a drag stays in the program |
| `screens` | One, of the surface's size |

Rally's events that desktops don't send: `host-metrics-changed`, `host-life`, `host-memory-low`; and `'pointer-cancel`, which Linux and Windows send too.

## What of a frame and a letter has to leave Racket

Nothing at first. The first trial measures on Android, where Racket is machine code. On iOS, where it is bytecode, the layer tree of "Redesign P2" should let
a scroll, a fling, or a moving or fading layer go on inside `rally-skia` without Racket. That is drawing, so it is no part of this interface.

## Open

1. **Two numbers for one thing.** The ring counts places in code points, UIKit and Android in UTF-16. The library converts, only within the text it has a copy of.
2. **An edit that arrives while the document changes by itself.** The edit names places in the document of the state it was made on. Rally needs the changes since
   then to move them: rally-text keeps those. If they are gone, the edit is refused and the state is sent anew.
3. **Composition.** Chinese, Japanese and Korean keyboards are to be tried first, before anything is built on the text part.
4. **iOS's scenes**: one, for now.
5. **Two programs side by side, several windows on an iPad**: one surface now, on purpose. The struct sizes leave room; the function signatures don't.
6. **A paused program.** Racket collects and then waits in a foreign call until it is resumed. Its parallel threads go on meanwhile, and alarms that came due come all at once:
   Rally has to join them.

## Weighed in review

- The graphics card has no call yet. It needs a begin and an end of its own, with a lock that the system's thread can wait on for a limited time, because Android's
  window may not be used once its end was told, and iOS refuses such work in the background. It comes after the pixels stand.
- `order` says what a surface takes as it is. Rally draws BGRA and Android's window takes RGBA, so the library changes them for now; rally-skia can draw both later.
- On iOS `hasText` answers yes when `before` is above 0 or the copy is empty but a field has the focus, so that Backspace comes in either case.
- Android's activity handles rotation, size, keyboard and look itself (`android:configChanges`). `PH_ENDING` is sent only when it is really finishing.
- The bytes of `ph_ask` for each service are written down here with the first service that uses it.
