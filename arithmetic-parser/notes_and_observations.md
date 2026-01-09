Removed prefix minus from constant lexeme definition.


# Algorithm?
- All terminal exchange parent pointer, if p(v) is production.
p(v) = p(p(v))
p(p(v)) = v

- If constant's parent, don't exchange.

- Heuristics for pointer exchange conflicts, seemingly operators win over contents.


# Weird stuff
What should we do with variables???? does it even make sense to have it???