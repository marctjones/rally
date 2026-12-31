# Testing and releasing Rally

The aim is that a full round on GitHub finds nothing: each kind of failure has a cheaper place to show.

## While a change is made: a quick run

As soon as a change is written, its test files run on macOS, Linux and Windows, from any machine and without a tag. Push the branch, then

```
gh api -X POST repos/marctjones/rally/actions/workflows/test.yml/dispatches -f ref=BRANCH \
  -f 'inputs[system]=all' -f 'inputs[tests]=rally-tests/rally-keys-test.rkt rally/platform/tests/*.rkt'
```

- `system` is `all`, `macos`, `linux` or `windows`. `tests` are paths and patterns with spaces between them; the source files with tests
  inside them count too. A name that matches nothing is an error.
- Name every file in one run: a newer quick run of the same branch and system stops the one before it.
- Above all for what differs between systems: windows, keys, fonts and text widths, files, processes, the sandbox.

## Foreign calls against the headers

After a change to a foreign function, a structure, a COM method, a message to Cocoa or a number of the system's: what the sources say of them is compiled against each system's own headers, on Linux (x86-64 and ARM64), macOS and Windows
(both for ARM64 and x86-64). Nothing is run and no window opens. It takes about three minutes, and a full round and the native libraries' builds do the same (`foreign.yml`).

```
gh api -X POST repos/marctjones/rally/actions/workflows/test.yml/dispatches -f ref=BRANCH -f 'inputs[system]=all' -f 'inputs[tests]=headers'
```

An error names the module and the line, the argument that is wrong, and what the header has: `rally/private/host/gtk/ffi.rkt:58 ... argument<3, int, rally::Int<long int> >`. The run's artifact `foreign` has the report of what
is covered and what is not. On one's own machine, with GTK's, libsecret's, CUPS', Enchant's, SQLite's and ICU's headers:

```
racket rally-tools/foreign-check.rkt --emit linux /tmp/foreign
cd /tmp/foreign; g++ -std=c++17 -fsyntax-only $(pkg-config --cflags gtk4 libsecret-1 enchant-2 sqlite3) linux.cpp
```

## Before a release: the whole Linux suite

The suite, the sources' own tests and the manual's test run on a cloud machine first, on the commit that is to be released. A full round does
not start before they pass. Of the eleven rounds that failed on 24 and 25
December 2026, four failed on every system, so Linux alone would have shown it.

Releases that are ready at the same time go out as one, with one round: the highest version, whose section in `CHANGELOG.md` names what each
of them brought.

## One full round, on the release's commit

1. Everything is in it: version numbers (`info.rkt`, and those of `rally-platform/`, `rally-web-page/` and `rally-search/` with the tags they name), `CHANGELOG.md`, `README.md`, the native set's number and addresses.
2. Start it, and write down the commit. The commit that is tagged is the one that the round ran on, or differs from it in text alone.
   ```
   gh api -X POST repos/marctjones/rally/actions/workflows/test.yml/dispatches -f ref=BRANCH -f 'inputs[system]=all'
   ```
   A tag `try-all-N` does the same, but cannot use what earlier runs of the branch cached. A newer round of the same branch stops the
   older one; other branches go on beside it.
   After a round that passed, a change of nothing but text (`CHANGELOG.md`, `README.md`, `docs/`) needs no new one.
3. If the native libraries are new, start their trial at the same time:
   `gh api -X POST repos/marctjones/rally/actions/workflows/libraries.yml/dispatches -f ref=BRANCH`.

The round uses the newest Racket that Rally is tested with (`RACKET_VERSION` and `RACKET_ON_WINDOWS` in `test.yml`) on all three systems, and runs the suite on Linux on
the oldest one that Rally promises to work with too.

When something fails:

- Find the cause first. What failed once and passes the next time is a fault too, in Rally or in the test.
- A fault of GitHub's machine: run only the failed jobs again (`gh api -X POST repos/marctjones/rally/actions/runs/RUN/rerun-failed-jobs`).
- A fix that changes only tests or one system's code: a quick run of those tests, then a round with `inputs[system]` for that system alone.
- A fix in code that all systems share: the Linux suite, then a full round.

## Publishing

1. New native libraries: make the tag `rally-native-VERSION` on the release's commit (below), and start `libraries.yml` for it. It publishes the packages that the trial built and
   tested, if nothing they are made from has changed since, and builds them only if there is no such trial. This cannot be undone.
2. Install the release's commit into an empty folder, and update from the last release, on macOS and Linux. Only this shows an
   install that is broken.
   ```
   gh api -X POST repos/marctjones/rally/actions/workflows/test.yml/dispatches -f ref=BRANCH -f 'inputs[install]=vLAST'
   ```
   It can run before step 1 too, with `-f 'inputs[libraries]=RUN'`: the run of `libraries.yml` that built the packages.
3. `develop` and `main` go to the commit that passed. Then make the tag `vVERSION` on it, and start `manual.yml` for it, which replaces the
   manual on the web: only ever for the newest version.
4. Fill the caches that every new branch starts from, by a quick run on `main`:
   ```
   gh api -X POST repos/marctjones/rally/actions/workflows/test.yml/dispatches -f ref=main \
     -f 'inputs[system]=all' -f 'inputs[tests]=rally-tests/rally-keys-test.rkt'
   ```

### Making a tag

The workflow `tag` makes one, from any machine that may start workflows (Marc, 2026-12-29). It never moves or deletes a tag. A version's commit has to be on `main` or
`develop`, and that of the libraries on any branch. It does not ask whether the checks passed: that is known before it is started.

```
gh api -X POST repos/marctjones/rally/actions/workflows/tag.yml/dispatches -f ref=main \
  -f 'inputs[tag]=vVERSION' -f 'inputs[commit]=THE FULL COMMIT ID'
```

A tag made so starts nothing. When it is there, start what belongs to it, with the tag as the ref:

```
gh api -X POST repos/marctjones/rally/actions/workflows/manual.yml/dispatches -f ref=vVERSION
gh api -X POST repos/marctjones/rally/actions/workflows/libraries.yml/dispatches -f ref=rally-native-VERSION
```

A tag pushed by a person starts them by itself.

## Tests that do not depend on the machine's speed

A machine of GitHub's may stand still for a second. A test that needs something to happen waits for that thing, 30 seconds at most, and does
not look after a fixed time. A test's own clock is better than the computer's.

## What a round takes

Measured on 25 December 2026, the same 8,169 tests each time but for a macOS test file that failed in the first:

| | the slowest machine | all machines together |
| --- | --- | --- |
| one machine for each system (try-all-31) | 27 min | 69 min |
| three for each system, each set up from nothing (try-all-32, on 0.24) | 17 min | 122 min |
| three for each system, with the caches | 11 min | 69 min |
| a quick run of about 20 files, nothing cached | 5 min | 13 min |

A trial of the native libraries takes 22 minutes, and 64 of all machines together.

## When a new Racket comes out

1. The whole Linux suite on it, on a cloud machine, and on the versions between it and the oldest: a fault may show only there (#705).
   Compare start, memory and typing with the version before.
2. A round on it, on all three systems: `-f 'inputs[system]=all' -f 'inputs[racket]=VERSION'`.
3. When that passes, the version changes in `test.yml`, `.github/actions/setup/action.yml` and `README.md`. The workflows that publish
   (`libraries.yml`, `programs.yml`, `manual.yml`) and `bench.yml` have versions of their own: change one when its next trial can show that it works.
4. Look whether the licence files of the new Racket and its version of Chez Scheme still fit `rally-bundle/licenses/chez-scheme`.
