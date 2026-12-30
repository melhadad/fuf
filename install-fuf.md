# Installing and Using FUF and SURGE

The same instructions, with an introduction to the system, are at <https://bgunlp.github.io/fuf/>.

## Prebuilt versions (December 2026)

This is the quickest way to try FUF and SURGE. Each download is a single program with everything included, so you do not need to install Lisp.

| System | Download | Requires |
|---|---|---|
| Mac | [surge-mac-arm64](https://bgunlp.github.io/fuf/surge-mac-arm64-2026-12-27.zip) (12 MB) | Apple silicon (M1 or later), macOS 12 or later |
| Windows | [surge-windows-x64](https://bgunlp.github.io/fuf/surge-windows-x64-2026-12-27.zip) (13 MB) | 64-bit Windows 10 or later |
| Linux | [surge-linux-x64](https://bgunlp.github.io/fuf/surge-linux-x64-2026-12-27.zip) (13 MB) | 64-bit Intel or AMD processor, glibc 2.35 or later (such as Ubuntu 22.04) |

All three were built on December 27, 2026, with SBCL 2.6.11 (released November 29, 2026). They contain FUF 5.4, SURGE 2.2, the SURGE test inputs and a notebook.

**SURGE 2.4 is newer than these downloads.** For 2.4, use [Docker](#docker) or [install from source](#install-from-source).

**Mac.** In Terminal, enter:

```
curl -LO https://bgunlp.github.io/fuf/surge-mac-arm64-2026-12-27.zip
unzip surge-mac-arm64-2026-12-27.zip
cd surge-mac
./surge
```

If you download the file with a browser instead, macOS may refuse to open the program because it is not signed by a registered developer. To allow it, run `xattr -d com.apple.quarantine surge` in the `surge-mac` folder.

**Windows.** Download the file, right-click it and choose *Extract All*. Then open the `surge-windows` folder and double-click `surge.exe`. Windows may show a warning because the program is not signed. To continue, choose *More info*, then *Run anyway*.

**Linux.** In a terminal, enter:

```
curl -LO https://bgunlp.github.io/fuf/surge-linux-x64-2026-12-27.zip
unzip surge-linux-x64-2026-12-27.zip
cd surge-linux
./surge
```

**On all systems**, try one of the included tests at the `*` prompt:

```lisp
(test :item 't1)
```

You can then go straight to [Generate a sentence](#generate-a-sentence). To leave, enter `(sb-ext:exit)`.

## Notebook

The prebuilt versions include a Jupyter notebook with examples: testing inputs, turning a sentence into questions, and generating a clause in every tense. You need [Python](https://www.python.org/downloads/) 3.9 or later, but not Docker or Lisp.

Open a terminal in the unzipped folder (`surge-mac`, `surge-windows` or `surge-linux`) and enter:

| System | Command |
|---|---|
| Mac, Linux | `python3 start-notebook.py` |
| Windows | `py start-notebook.py` |

The notebook opens in your browser. The first run needs an internet connection and takes a minute or two, because it downloads Jupyter into a folder called `jupyter` next to the program. Nothing is installed elsewhere. To stop the notebook, press Ctrl+C in the terminal.

On Ubuntu and Debian, you may first need to run `sudo apt install python3-venv`.

## Docker

If you prefer [Docker](https://docs.docker.com/get-started/get-docker/), you can run the same notebook in a container. This also works on systems without a prebuilt version, such as Intel Macs. Build the image once, which takes a few minutes:

```
docker build -t fuf https://github.com/melhadad/fuf.git
```

Then start it, and open [http://localhost:8888](http://localhost:8888) in your browser:

```
docker run --rm -p 127.0.0.1:8888:8888 fuf
```

The notebook has no password, so keep `127.0.0.1` in the command: it blocks connections from other computers. Your changes are lost when the container stops. To keep your own notebooks, share a folder with the container and save them in `work`:

```
docker run --rm -p 127.0.0.1:8888:8888 -v "$PWD/notebooks:/home/surge/work" fuf
```

To use the Lisp prompt instead of the notebook, run `docker run --rm -it fuf surge`.

## Install from source

1. Install [SBCL](https://www.sbcl.org/platform-table.html), a Common Lisp compiler. On macOS with Homebrew, use `brew install sbcl`.
2. Get the source, which is on [GitHub](https://github.com/melhadad/fuf). Run `git clone https://github.com/melhadad/fuf.git` in your home folder. This creates a folder called `fuf`. (The older [fuf54.zip](https://bgunlp.github.io/fuf/fuf54.zip) contains SURGE 2.2.)
3. Start `sbcl` and enter:

```lisp
(require :asdf)
(asdf:initialize-source-registry
  '(:source-registry (:tree (:home "fuf"))
                     :inherit-configuration))
(asdf:load-system :surge24)
(in-package :fug5)
```

In SURGE 2.2 this system was called `surge22`.

The first load compiles the system and prints many warnings, which you can ignore.

To avoid retyping the first two commands, put them in a file called `.sbclrc` in your home folder.

These steps were tested with SBCL 2.4.0 and 2.6.11 on macOS.

## Generate a sentence

Use `uni-string` to turn an input into a sentence:

```lisp
(uni-string
  '((cat clause)
    (tense past)
    (proc ((type ascriptive) (mode attributive)))
    (partic ((carrier ((lex "car") (cat common)
                       (distance near)))
             (attribute ((lex "expensive") (cat ap)))))))
```

The easiest way to write a new input is to start from a similar one in `fuf/surge/inputs`.

Inputs written for SURGE 2.2 can still be used, but some defaults have changed. See [what is new in SURGE 2.4](https://github.com/melhadad/fuf/blob/master/surge/doc/update.2.4.md).

## Test your inputs

`def-test` pairs an input with the sentence you expect:

```lisp
(def-test my-test
  "This car is expensive."
  ((cat clause)
   (proc ((type ascriptive) (mode attributive)))
   (partic ((carrier ((lex "car") (cat common)
                      (distance near)))
            (attribute ((lex "expensive") (cat ap)))))))

(test :item 'my-test)
```

If you keep tests in a file, start it with `(in-package :fug5)`. A successful test ends like this:

```
MY-TEST --> "This car is expensive."
[Used 149 backtracking points - 47 wrong branches - 11 undos]
OK
1 test run - 1 correct.
```

Otherwise, the output shows what went wrong:

| Output | Meaning |
|---|---|
| `Expected NIL` | No test has this name. |
| `Instead "<fail>"` | The input is not compatible with what SURGE expects. |
| `Instead` followed by another sentence | The input is valid but describes a different sentence. |
| `Unification stopped after 2001 backtracking points` | The search was too long. The input is too complex, or it leads the grammar into an exhaustive search. |

## Debug an input

Tracing shows each step of the unification:

```lisp
(trace-on)
(trace-level 30)  ; least detail
(trace-level 0)   ; most detail
(trace-off)
```

## Run the included tests

Loading a test system also runs its tests:

```lisp
(asdf:load-system :surge24-test)  ; SURGE
(asdf:load-system :fuf54-test)    ; FUF example grammars
```

All 2,583 SURGE tests and 551 word forms are correct with SBCL 2.6.11. A few tests of the older FUF example grammars fail.

## Use Emacs

For a more comfortable environment, use Emacs with [SLIME](https://slime.common-lisp.dev/), which you can install through [Quicklisp](https://www.quicklisp.org/beta/). Start Lisp with `M-x slime`, then enter the same commands as above.

Last modified December 29, 2026 - Michael Elhadad
