#!/bin/bash
# Packages the surge program found in the current folder.
#   package.sh mac|windows|linux path-to-SBCL-COPYING output-folder
set -e
SYSTEM="$1"; COPYING="$2"; OUT="$3"; ROOT="$(cd "$(dirname "$0")/.." && pwd)"
case "$SYSTEM" in
  mac)     NAME=Mac; ARCH=arm64; RUN=./surge; PY=python3; EXE=surge; NEEDS="a Mac with Apple silicon (M1 or later) and macOS 12 or later" ;;
  windows) NAME=Windows; ARCH=x64; RUN=surge.exe; PY=py; EXE=surge.exe; NEEDS="64-bit Windows 10 or later" ;;
  linux)   NAME=Linux; ARCH=x64; RUN=./surge; PY=python3; EXE=surge; NEEDS="64-bit Linux on an Intel or AMD processor, with glibc 2.35 or later" ;;
esac
P="$OUT/surge-$SYSTEM"; mkdir -p "$P"
cp "$EXE" "$P/"
cp "$ROOT"/notebook/{surge_kernel.py,start-notebook.py,SURGE-2.4.ipynb} "$P/"
cp -R "$ROOT/surge/inputs" "$P/inputs"
cp "$ROOT/LICENSE" "$P/LICENSE.txt"; cp "$COPYING" "$P/LICENSE-SBCL.txt"
cat > "$P/README.txt" <<R
FUF 5.4 and SURGE 2.4, prebuilt for $NAME

Copyright 1987-2027 Michael Elhadad. Released under the MIT License (LICENSE.txt).

Built on $BUILD_DATE with SBCL $SBCL.
Requires $NEEDS.

To start, run $RUN, then try:

  (test :item 't1)

To leave, enter (sb-ext:exit).

To use the notebook instead, install Python 3.9 or later and run:

  $PY start-notebook.py

Instructions and source code: https://bgunlp.github.io/fuf/
What is new in SURGE 2.4: https://github.com/melhadad/fuf/blob/master/surge/doc/update.2.4.md

This program includes SBCL (https://www.sbcl.org). See LICENSE-SBCL.txt.
R
cd "$OUT"; Z="surge-$SYSTEM-$ARCH-$(date +%F).zip"
if command -v zip >/dev/null; then zip -q -9 -X -r "$Z" "surge-$SYSTEM"; else 7z a -tzip -mx=9 "$Z" "surge-$SYSTEM" >/dev/null; fi
ls -l "$Z"
