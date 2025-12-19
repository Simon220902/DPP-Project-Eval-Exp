Paper grammar:
```
a = [0-9]+;
ignore = \s|\n|\t|\r;

E = T E';
E' = "+" T E' | ;
T = a | "[" E "]" ;
```

Conjecture about numbering of productions and terminals:


```
#productions
0 : E -> T E'
1 : E' -> "+" T E'
2 : E' -> 
3 : T -> a
4 : T -> "[" E "]"

#terminals
0 : a
1 : "+"
2 : "["
3 : "]"

```

Result of running:

```
[0]> parse "1+[2+3]"
            01234567 -- Where this is to help "indexing" wrt. terminals
```



is

```
#some
0  [(0, #production 0),
1   (0, #production 3),
2   (1, #terminal 0 (0, 1)),
3   (0, #production 1),
4   (3, #terminal 1 (1, 2)),
5   (3, #production 4),
6   (5, #terminal 2 (2, 3)),
7   (5, #production 0),
8   (7, #production 3),
9   (8, #terminal 0 (3, 4)),
10  (7, #production 1),
11  (10, #terminal 1 (4, 5)),
12  (10, #production 3),
13  (12, #terminal 0 (5, 6)),
14  (10, #production 2),
15  (5, #terminal 3 (6, 7)),
16  (3, #production 2)]
```

FROM ALPACC README:
First element in each tuple is the parent index of each node,
and we define the root node to be its own parent. The second
element in each tuple is the actual node. A node is either a
production or a terminal, and they are enumerated seperately.
They are also enumerated in the order they are defined (besides
ignore it will be included). So if we look at the first element
then its parent is itself and the node is a production #production 0.
The first production defined is E = T E' which is the starting
production and has been given the value 0. If we look at the element
(1, #terminal 0 (0, 1)) then its parent is at index 1 and its terminal
is a. (0, 1)) is the span of the substring that token corresponds to
in the input string.

### Drawing the above parse tree as a graph
![An image trying to visualize the structure of the parse-tree.](parse_tree_structure.png)


The question then is how we get it to something of a more "reducible" form.
For some of the nodes it is easy as they simply disappear like Production2 nodes. Production3 nodes always lead to a number terminal?