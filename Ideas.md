Okay what's the idea?

The given prompt was:

---
## Evaluating Expressions

There is an old article about evaluating expressions in parallel, part
of the implementation can be found
[here](https://github.com/diku-dk/containers/blob/main/lib/github.com/diku-dk/containers/reduction_tree.fut).
It would be interesting to use this together with the
[Alpacc](https://github.com/diku-dk/alpacc) parser generator to have
data-parallel parsing and evaluation of expressions.  There are other
ways this can be done like using Parallel Tree Contraction [2] and it
is possible to use this for other problems [3].

[1] Ilan Bar-on and Uzi Vishkin. 1985. Optimal parallel generation of
a computation tree form. ACM Trans. Program. Lang. Syst. 7, 2 (April
1985), 348–357. https://doi.org/10.1145/3318.3478

[2] Margaret Reid-Miller, Gary L. Miller, and Francesmary
Modugno. List Ranking and Parallel Tree Contraction. In John Reif,
editor, Synthesis of Parallel Algorithms, pp. 115–194, Morgan
Kaufmann, 1993. https://www.cs.cmu.edu/~glmiller/Publications/Papers/ReMiMo93.pdf

[3] "Tree Contraction." Wikipedia, Wikimedia Foundation, 10 Dec. 2025,
en.wikipedia.org/wiki/Tree_contraction.

---

Troels instead gave the following outline:

1. Generate the parse tree via Alpacc and turn it into a more directly usable AST (tree contraction? can't remember exactly what he called it).

2. Maybe "stabilize" the tree further turning it from a binary-tree to an nary-tree. I.e. $1+1+ \cdots +1$ which as a binary AST would be very heavy to one side, which could maybe be made to an n-tree with root $+$ and then just $n-1$ ones.

3. Evaluate this AST?

Some possibly useful links?
- [Aaron Hsu's PhD dissertation, which was also mentioned in the course. (Section 3?)](https://github.com/diku-dk/dpp-e2025-pub/blob/main/material/week3/hsu_dissertation.pdf)
- [Compiler for C-like language made in Futhark](https://github.com/Snektron/pareas)
- [Master's Thesis about the frontend of the compiler](https://theses.liacs.nl/pdf/2020-2021-VoetterRobin.pdf)


I (Simon) have gotten Alpacc to run, though beware that you yourself have to add the packages etc. via `futhark pkg`. I have put the parser (i.e. the parser generated when running the example on the Alpacc readme) in the folder `example-parser` and have added the `futhark.pkg`. Run `futhark pkg sync` to get the needed libraries and then you can see the output of the parser in the REPL by loading in the parser and running `parse "1+3+[4+5]"`.
