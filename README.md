fuf and surge
===

Functional Unification Formalism

and

Systemic Unification-based Realization Grammar for English

FUF 5.4 and SURGE 2.4


All the material included in this package is Copyright 1987-2027 by

          Michael Elhadad
          Ben Gurion University
          Dept. of Computer Science
          Beer Sheva, 84105  ISRAEL
          elhadad at cs.bgu.ac.il

This repository contains FUF 5.4, a system of natural language generation
based on the formalism of Functional Unification Grammars.  

SURGE is a large grammar of English written in FUF used for surface realization in natural language generation.
It maps "deep syntax / lexicalized semantic" input specifications to fluent English sentences.

SURGE is written in FUF.
FUF is an interpreter written in CommonLisp.

SURGE 2.4 is new in December 2026. It corrects errors of SURGE 2.2, adds constructions, and has a better morphology.
Some defaults have changed. See [what is new](surge/doc/update.2.4.md).

To try it, download a prebuilt version for Mac, Windows or Linux, with no Lisp installation needed.
A Jupyter notebook is included, and a Dockerfile is provided. See the [instructions](install-fuf.md).

## License

Released under the [MIT License](LICENSE). The file `src/psgraph.lisp`, by Joseph Bates, is not part of FUF and is not under copyright.
