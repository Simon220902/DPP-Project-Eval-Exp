Removed prefix minus from constant lexeme definition.


# Algorithm?
- All terminal exchange parent pointer, if p(v) is production.
p(v) = p(p(v))
p(p(v)) = v

- If constant's parent, don't exchange.

- Heuristics for pointer exchange conflicts, seemingly operators win over contents.


# Weird stuff
What should we do with variables???? does it even make sense to have it???


# Tree Contraction

Important stuff to remember:
- Keep an array Arg of 2n entries (and Arg(v) = ARG[2*v] + ARG[2*v+1]). And the rake operation updates the parent's ARG entry corresponding to itself.


[Reid-Miller, Miller & Modugno](Figure 2.15 is wrong the last step is wrong in that the lowest plus node that gets compressed should have been raked.)