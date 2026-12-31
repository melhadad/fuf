= SURGE 2.4

All the material included in this package is 

          Copyright (C) 1987-2027 by
          Michael Elhadad
          Ben Gurion University
          Dept. Computer Science
          Beer Sheva, 84105  ISRAEL
          <http://www.cs.bgu.ac.il/~elhadad/>
          elhadad@cs.bgu.ac.il

Released under the MIT License. See the file LICENSE.

This distribution contains SURGE 2.4, a large generation grammar of English
written in FUF.
SURGE is packaged with a FUF interpreter written in CommonLisp.


== Installation Guide

- Make sure FUF is installed correctly.
- After loading FUF in Common Lisp, load the system surge24.  To run the tests
  too, load surge24-test.


== Release Notes

SURGE 2.4 (December 2026):

- It corrects errors of SURGE 2.2 and adds constructions.  Some defaults have
  changed.  See doc/update.2.4.md.

- It has most of the improvements of SURGE 2.3, the version of Charles Callaway
  (2005, with changes by Yael Netzer), programmed again.

- inputs/new-in-24.lisp shows each construction that is new, with a few
  examples, and inputs/fixed-in-24.lisp each bug of 2.2 that is fixed.
  inputs/surge24.lisp and inputs/tpattern.lisp have more tests of both, and
  inputs/words.lisp checks the morphology.

SURGE 2.2:

- binding contains code to add treatment of obligatory
  pronominalization within a clause (examples like "John hates
  himself").  Examples in binding-examples.l illustrate limitations.
  This is work done by Yael Netzer (yaeln@cs.bgu.ac.il).
  It has not been adapted to SURGE 2.4.

- extensive unit tests have been added to adverbial system.
