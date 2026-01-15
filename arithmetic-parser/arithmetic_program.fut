import "lib/github.com/diku-dk/containers/opt"
module Arithmetic = {
  import "arithmetic"
  let parse = parse
  type node = parser.node u8 u8
}
module Arithmetic2 = {
  import "arithmetic2"
  let parse = parse
  type node = parser.node u8 u8
}

--            (v, p(v), p(p(v)))
type change = (i64, i64, i64)

-- Given a node id, figure out if we could exchange parent pointers
def makeChange ((tree: [](i64, Arithmetic.node))) (v_idx: i64) : opt change =
  let (p_idx, rule) = tree[v_idx]
  in match rule
     case #production _ -> #none
     case #terminal _ _ ->
       let (pp_idx, p_rule) = tree[p_idx]
       in match p_rule
          case #production _ -> #some (v_idx, p_idx, pp_idx)
          case #terminal _ _ -> #none

def continue [n] (changes: [n]change) : bool = 
  -- let tmp = scatter [false] (map (\c -> if c == (-1, -1, -1) then -1 else 0) changes) (replicate n true)
  -- in tmp[0]
  length changes != 0

-- Get all potential changes
def getChanges ((tree: [](i64, Arithmetic.node))) : []change =
  map (makeChange tree) (indices tree)
  |> map (from_opt (-1, -1, -1))
  |> filter (!= (-1, -1, -1))

-- Given a set of changes, apply them to the tree, resolving any conflicts
-- (parent_indices, nodes)
def applyChanges [n] [m] (tree: [n](i64, Arithmetic.node)) (changes: [m]change) : [n](i64, Arithmetic.node) =
  -- Helper to check if a node is an operator
  let is_operator (node_idx: i64): bool =
    match tree[node_idx].1
    case #terminal ti _ -> ti == 4 || ti == 5 || ti == 6 || ti == 7
    case #production _ -> false
  -- Resolve conflicts: operators win over non-operators when parents match
  let resolve_conflict (a: change) (b: change): change =
    let (a_idx, a_p, _) = a
    let (b_idx, b_p, _) = b
    in if a_idx == -1
       then b
       else if b_idx == -1
       then a
       else if a_p == b_p
       then -- Parents match: operator wins
            if is_operator a_idx then a else b
       else a
  -- Parents differ: keep first

  -- Find the changes that should be applied. We use (-1, -1, -1) as neutral/nil element
  let ne = (-1, -1, -1)
  let (_, pis, _) = unzip3 changes
  let dest = replicate n ne
  let changes' = reduce_by_index dest resolve_conflict ne pis changes
  -- if pi == ppi then pi is a root. In this case, both i and pi should have i as parent
  let (is, vs) =
    map (\(i, pi, ppi) ->
           if pi == ppi
           then [(pi, i), (i, i)]
           else if i == -1
           then [(i,i), (i,i)]
           else [(pi, i), (i, ppi)])
        changes'
    |> flatten
    |> unzip
  -- Scatter into the tree
  let (parents, nodes) = unzip tree
  let parents' = scatter (copy parents) is vs
  let is_num (node_idx: i64): bool =
    match tree[node_idx].1
    case #terminal ti _ -> !(ti == 4 || ti == 5 || ti == 6 || ti == 7)
    case #production _ -> false
  let is_prod (node_idx: i64): bool =
    match tree[node_idx].1
    case #terminal _ _ -> false
    case #production _ -> true
  let is_paren (node_idx: i64): bool =
    match tree[node_idx].1
    case #terminal ti _ -> ti == 2 || ti == 3
    case #production _ -> false
  let illegal_parent v p = is_num p && !(is_prod v) && !(is_paren v)
  let exists_illegal_parent = reduce (||) false (map2 illegal_parent (indices parents') parents')
  in if exists_illegal_parent then zip parents' nodes else  assert false (zip parents' nodes) --(zip parents' nodes)


def makeAST (tree: [](i64, Arithmetic.node)) : [](i64, Arithmetic.node) =
  let tree =
    map (\(pi, n) ->
           match n
           case #production _ -> (pi, n)
           case #terminal ni _ ->
             if ni == 2 || ni == 3
             then (pi, #production 0)
             else (pi, n))
        tree
  let changes = getChanges tree
  let keep_going = continue changes
  let (_, tree, _) =
    loop (changes, tree, keep_going) while keep_going do
      let tree' = applyChanges tree changes
      let changes' = getChanges tree'
      let keep_going' = continue changes'
      in (changes', tree', keep_going')
  let terminal_indices =
    filter (\i ->
              match (tree[i]).1
              case #production _ -> false
              case #terminal _ _ -> true)
           (indices tree)
  let index_map = scatter (replicate (length tree) (-1)) terminal_indices (indices terminal_indices)
  in map (\i ->
            let (pi, node) = tree[i]
            in (index_map[pi], node))
         terminal_indices



-- For arithmetic2.fut
-- T "num": 0
-- TLit "(": 1
-- TLit ")": 2
-- TLit "*": 3
-- TLit "+": 4
-- TLit "-": 5
-- TLit "/": 6
-- T "ignore": 7

def applyChanges2 [n] [m] (tree: [n](i64, Arithmetic2.node)) (changes: [m]change) : [n](i64, Arithmetic2.node) =
  -- Helper to check if a node is an operator
  let is_operator (node_idx: i64): bool =
    match tree[node_idx].1
    case #terminal ti _ -> ti == 3 || ti == 4 || ti == 5 || ti == 6
    case #production _ -> false
  -- Resolve conflicts: operators win over non-operators when parents match
  let resolve_conflict (a: change) (b: change): change =
    let (a_idx, a_p, _) = a
    let (b_idx, b_p, _) = b
    in if a_idx == -1
       then b
       else if b_idx == -1
       then a
       else if a_p == b_p
       then -- Parents match: operator wins
            if is_operator a_idx then a else b
       else a
  -- Parents differ: keep first

  -- Find the changes that should be applied. We use (-1, -1, -1) as neutral/nil element
  let ne = (-1, -1, -1)
  let (_, pis, _) = unzip3 changes
  let dest = replicate n ne
  let changes' = reduce_by_index dest resolve_conflict ne pis changes
  let changes' = filter (\(v, _, _) -> v != -1) changes'
  -- if pi == ppi then pi is a root. In this case, both i and pi should have i as parent
  let (is, vs) =
    map (\(i, pi, ppi) ->
           if pi == ppi
           then [(pi, i), (i, i)]
           else [(pi, i), (i, ppi)])
        changes'
    |> flatten
    |> unzip
  -- Scatter into the tree
  let (parents, nodes) = unzip tree
  let parents' = scatter (copy parents) is vs
  let is_num (node_idx: i64): bool =
    match tree[node_idx].1
    case #terminal ti _ -> !(ti == 3 || ti == 4 || ti == 5 || ti == 6)
    case #production _ -> false
  let is_prod (node_idx: i64): bool =
    match tree[node_idx].1
    case #terminal _ _ -> false
    case #production _ -> true
  let is_paren (node_idx: i64): bool =
    match tree[node_idx].1
    case #terminal ti _ -> ti == 1 || ti == 2
    case #production _ -> false
  let illegal_parent v p = is_num p && !(is_prod v) && !(is_paren v)
  let exists_illegal_parent = reduce (||) false (map2 illegal_parent (indices parents') parents')
  in if exists_illegal_parent then zip parents' nodes else  assert false (zip parents' nodes) --(zip parents' nodes)

def makeAST2 (tree: [](i64, Arithmetic2.node)) : [](i64, Arithmetic2.node) =
  let tree =
    map (\(pi, n) ->
           match n
           case #production _ -> (pi, n)
           case #terminal ni _ ->
             if ni == 1 || ni == 2
             then (pi, #production 0)
             else (pi, n))
        tree
  -- Terminal Encoding: 
  -- T "num": 0
  -- TLit "(": 1
  -- TLit ")": 2
  -- TLit "*": 3
  -- TLit "+": 4
  -- TLit "-": 5
  -- TLit "/": 6
  -- T "ignore": 7
  let changes = getChanges tree
  let keep_going = continue changes
  let (_, tree, _) =
    loop (changes, tree, keep_going) while keep_going do
      let tree' = applyChanges2 tree changes
      let changes' = getChanges tree'
      let keep_going' = continue changes'
      in (changes', tree', keep_going')
  let terminal_indices =
    filter (\i ->
              match (tree[i]).1
              case #production _ -> false
              case #terminal _ _ -> true)
           (indices tree)
  let index_map = scatter (replicate (length tree) (-1)) terminal_indices (indices terminal_indices)
  in map (\i ->
            let (pi, node) = tree[i]
            in (index_map[pi], node))
         terminal_indices




-- Making "actual" AST instead of the CST with all production nodes removeds
-- Beginning of flattening helpers (from the handed out util.fut from Weekly Assignment 2)
def mkFlagArray 't [m]
                (aoa_shp: [m]i64)
                (zero: t)
                -- aoa_shp=[0,3,1,0,4,2,0]
                (aoa_val: [m]t) : ([m]i64, []t) =
  -- aoa_val=[1,1,1,1,1,1,1]
  let shp_rot =
    map (\i ->
           if i == 0
           then 0
           else -- shp_rot=[0,0,3,1,0,4,2]
                aoa_shp[i - 1])
        (iota m)
  let shp_scn = scan (+) 0 shp_rot
  -- shp_scn=[0,0,3,4,4,8,10]
  let aoa_len =
    if m == 0
    then 0i64
    else --aoa_len = 10
         shp_scn[m - 1] + aoa_shp[m - 1]
  let shp_ind =
    map2 (\shp ind ->
            -- shp_ind=
            if shp == 0
            then -1i64
            else --  [-1,0,3,-1,4,8,-1]
                 ind)
         -- scatter
         aoa_shp
         shp_scn
  --   [0,0,0,0,0,0,0,0,0,0]
  let r =
    scatter (replicate aoa_len zero)
            --   [-1,0,3,-1,4,8,-1]
            shp_ind
            aoa_val
  --   [1,1,1,1,1,1,1]
  in (shp_scn, r)

-- r = [1,0,0,1,1,0,0,0,1,0]

def sgmScan 't [n]
            (op: t -> t -> t)
            (ne: t)
            (flg: [n]bool)
            (arr: [n]t) : [n]t =
  let flgs_vals =
    zip flg arr
    |> scan (\(f1, x1) (f2, x2) ->
               let f = f1 || f2
               in if f2
                  then (f, x2)
                  else (f, op x1 x2))
            (false, ne)
  let (_, vals) = unzip flgs_vals
  in vals

-- Beginning of flattening helpers

-- #var (i64, i64) is due to Futhark not letting me put #var []u8, this is probably what we would want in the end, but this must suffice for now! (or we should have some vtable thing?)
type ast_node = #plus | #sub | #mul | #div | #num i32 | #var (i64, i64)

type ast_node2 = #plus | #sub | #mul | #div | #num f64


-- from slides "L6-advanced-techniques.pdf"

-- | #var (i64, i64) -- I think exclude var for now?
def is_digit (c: u8) = c >= '0' && c <= '9'
def dtoi (c: u8) : i32 = i32.u8 c - '0'

def atoi [n] (s: [n]u8) : i32 =
  let (sign, s) =
    if n > 0 && s[0] == '-'
    then (-1, drop 1 s)
    else (1, s)
  in sign
     * (loop (acc, i) = (0, 0)
        while i < length s do
          if is_digit s[i]
          then (acc * 10 + dtoi s[i], i + 1)
          else (acc, n)).0

def exscan f ne xs =
  map2 (\i x -> if i == 0 then ne else x)
       (indices xs)
       (rotate (-1) (scan f ne xs))

-- end of stuff from slides

-- assumes: tree has no element (_, #production _)
def makeActualAST (s: []u8) (tree: [](i64, Arithmetic.node)) : [](i64, opt ast_node) =
  let (parents, concrete_nodes) = unzip tree
  let ready_nodes =
    map (\n ->
           match n
           case #production _ -> #none
           -- sensitive to alpacc's terminal encoding
           case #terminal 5 _ -> #some (#plus)
           case #terminal 6 _ -> #some (#sub)
           case #terminal 4 _ -> #some (#mul)
           case #terminal 7 _ -> #some (#div)
           case #terminal 1 is -> #some (#var is)
           -- The last case here should only be #num
           case #terminal _ _ -> #none)
        concrete_nodes
  let (num_nodes_original_indices, num_nodes_info) =
    zip (indices concrete_nodes) concrete_nodes
    |> filter (\(_, n) ->
                 match n
                 case #terminal 0 _ -> true
                 case _ -> false)
    |> map (\(i, n) ->
              match n
              case #terminal _ (i1, i2) -> (i, (i1, i2 - i1))
              case _ -> let _ = iota (-1) in (i, (-1, -1)))
    |> unzip
  let (start_indices, length_of_strings) =
    unzip num_nodes_info
  -- Beginning of nested parallelism version
  -- let iotas = map iota length_of_strings
  -- let strings =
  --   iotas
  --   |> map2 (\start_index siota -> map (start_index +) siota) start_indices
  -- let new_nodes =
  --   let digits =
  --     strings
  --     |> map (map (\i -> let c = s[i] in if is_digit c then dtoi else if c == '-' then -1 else i32.highest))
  --   let scaled_digits =
  --     map2 (\siota digit_arr ->
  --             map (\ i d ->
  --                   let sign =
  --                     if digit_arr[0] == (-1)
  --                     then if i == 0 then 0 else -1
  --                     else 1
  --                   let power =
  --                     if digit_arr[0] == (-1) && i == 0
  --                     then 0
  --                     else length digit_arr - i - 1
  --                   in sign * d * 10 ** (i32.i64 power)
  --               ) siota digit_arr
  --             ) iotas digits
  --   let nums = map (reduce (+) 0) scaled_digits
  --   in map (\n -> #some (#num n)) nums
  -- End of nested parallelism

  -- Beginning of flattened version
  -- Helper values
  let n = reduce (+) 0 length_of_strings
  let m = length length_of_strings
  let (B1, iF) = mkFlagArray length_of_strings 0 (indices start_indices)
  let F = (mkFlagArray length_of_strings false (map (const true) start_indices)).1 :> [n]bool
  let II1 = sgmScan (+) 0 F (iF :> [n]i64)
  let II2 = map2 (\i sgm -> i - B1[sgm]) (iota n) II1
  -- Flattening rules from "L3and4-irreg-flattening.pdf"
  let iotas = II2
  -- map iota (slide 54)
  let strings = map2 (\sgmind i -> start_indices[sgmind] + i) II1 iotas
  -- scalar variant to outer map (slide 81)
  let new_nodes =
    let digits =
      -- clean map in map
      strings
      |> map (\i -> let c = s[i] in if is_digit c then dtoi c else if c == '-' then (-1) else i32.highest)
    let scaled_digits =
      -- scalar variant to outer map (slide 81)
      let digits_start_indices = exscan (+) 0 length_of_strings
      in map2 (\sgmind i ->
                 let sign = if digits[digits_start_indices[sgmind]] == (-1) then if i == 0 then 0 else -1 else 1
                 let digit = digits[digits_start_indices[sgmind] + i]
                 let power =
                   if digits[digits_start_indices[sgmind]] == (-1) && i == 0
                   then 0
                   else length_of_strings[sgmind] - i - 1
                 in sign * digit * 10 ** (i32.i64 power))
              II1
              iotas
    let nums =
      -- reduce inside map, but "cheating" via. histogram (slide 77) (don't know if it is the most efficient?)
      hist (+) 0 m II1 scaled_digits
    in map (\n -> #some (#num n)) nums
  -- End of flattened version
  let res = scatter ready_nodes (num_nodes_original_indices :> [m]i64) new_nodes |> zip parents
  let is_operator (node_idx: i64): bool =
    match tree[node_idx].1
    case #terminal ti _ -> ti == 3 || ti == 4 || ti == 5 || ti == 6 || ti == 7
    case #production _ -> false
  let illegal_parent p = if is_operator p then -1 else 0
  let tmp = scatter [true] (map illegal_parent parents) (map (const false) parents)
  in 
    if tmp[0] then res else assert false res























-- For Arithmetic2
-- T "num": 0
-- TLit "(": 1
-- TLit ")": 2
-- TLit "*": 3
-- TLit "+": 4
-- TLit "-": 5
-- TLit "/": 6
-- T "ignore": 7

def makeActualAST2 (s: []u8) (tree: [](i64, Arithmetic2.node)) : [](i64, opt ast_node2) =
  let (parents, concrete_nodes) = unzip tree
  let ready_nodes =
    map (\n ->
           match n
           case #production _ -> #none
           -- sensitive to alpacc's terminal encoding
           case #terminal 4 _ -> #some (#plus)
           case #terminal 5 _ -> #some (#sub)
           case #terminal 3 _ -> #some (#mul)
           case #terminal 6 _ -> #some (#div)

           -- The last case here should only be #num
           case #terminal _ _ -> #none)
        concrete_nodes
  let (num_nodes_original_indices, num_nodes_info) =
    zip (indices concrete_nodes) concrete_nodes
    |> filter (\(_, n) ->
                 match n
                 case #terminal 0 _ -> true
                 case _ -> false)
    |> map (\(i, n) ->
              match n
              case #terminal _ (i1, i2) -> (i, (i1, i2 - i1))
              case _ -> let _ = iota (-1) in (i, (-1, -1)))
    |> unzip
  let (start_indices, length_of_strings) =
    unzip num_nodes_info
  -- Beginning of nested parallelism version
  -- let iotas = map iota length_of_strings
  -- let strings =
  --   iotas
  --   |> map2 (\start_index siota -> map (start_index +) siota) start_indices
  -- let new_nodes =
  --   let digits =
  --     strings
  --     |> map (map (\i -> let c = s[i] in if is_digit c then dtoi else if c == '-' then -1 else i32.highest))
  --   let dot_indices =
  --     let dot_finder [l] (s : [l]u8) (i : i64) (j : i64) : i64 = -- assumes i,j \in {0, ..., l-1} and has l as neutral element
  --       let i' = if i < l && s[i] == '.' then i else l
  --       let j' = if j < l && s[j] == '.' then j else l
  --       in i64.min i' j'
  --     in map3 (\ s len siota -> reduce (dot_finder s) len siota ) strings length_of_strings iotas
  --   let scaled_digits =
  --     map2 (\siota digit_arr dot_idx ->
  --             map (\ i d ->
  --                   let sign =
  --                     if digit_arr[0] == (-1)
  --                     then if i == 0 then 0 else -1
  --                     else 1
  --                   let power =
  --                     if digit_arr[0] == (-1) && i == 0
  --                     then 0
  --                     else dot_idx - i + (if i < dot_idx then - 1 else 0)
  --                   in (f64.i32 sign) * (f64.i32 d) * 10.0 ** (f64.i64 power)
  --               ) siota digit_arr
  --             ) iotas digits dot_indices
  --   let nums = map (reduce (+) 0) scaled_digits
  --   in map (\n -> #some (#num n)) nums
  -- End of nested parallelism

  -- Beginning of flattened version
  -- Helper values
  let n = reduce (+) 0 length_of_strings
  let m = length length_of_strings
  let (B1, iF) = mkFlagArray length_of_strings 0 (indices start_indices)
  let F = (mkFlagArray length_of_strings false (map (const true) start_indices)).1 :> [n]bool
  let II1 = sgmScan (+) 0 F (iF :> [n]i64)
  let II2 = map2 (\i sgm -> i - B1[sgm]) (iota n) II1
  -- Flattening rules from "L3and4-irreg-flattening.pdf"
  let iotas = II2
  -- map iota (slide 54)
  let strings = map2 (\sgmind i -> start_indices[sgmind] + i) II1 iotas
  -- scalar variant to outer map (slide 81)
  let new_nodes =
    let digits =
      -- clean map in map
      strings
      |> map (\i -> let c = s[i] in if is_digit c then dtoi c else if c == '-' then (-1) else 0) -- The last 0 is if it is '.' -- if c == '.' then 0 else i32.highest)
    let digits_start_indices = exscan (+) 0 length_of_strings
    -- We can make the following "cheats" to make it easier to flatten.
    -- - map each with either its corresponding index in the list or i64.highest
    -- - reduce_by_index i64.min i64.highest
    -- - we map it, if it is i64.highest we replace it with the length of the corresponding.
    let dot_indices =
      let is = map2 (\stridx i -> if s[stridx] == '.' then i else i64.highest) strings iotas
      in  map2 (\len i -> if i == i64.highest then len else i) (length_of_strings :> [m]i64) (hist i64.min i64.highest m II1 is)
    let scaled_digits =
      -- scalar variant to outer map (slide 81)
      map2 (\sgmind i ->
            let sign =
              if digits[digits_start_indices[sgmind]] == (-1)
              then if i == 0 then 0 else -1
              else 1
            let digit = digits[digits_start_indices[sgmind] + i]
            let power =
              if digits[digits_start_indices[sgmind]] == (-1) && i == 0
              then 0
              else dot_indices[sgmind] - i + (if i < dot_indices[sgmind] then - 1 else 0)
            in (f64.i32 sign) * (f64.i32 digit) * 10.0 ** (f64.i64 power))
            II1
            iotas
    let nums =
      -- reduce inside map, but "cheating" via. histogram (slide 77) (don't know if it is the most efficient?)
      hist (+) 0 m II1 scaled_digits
    in map (\n -> #some (#num n)) nums
  -- End of flattened version
  in scatter ready_nodes (num_nodes_original_indices :> [m]i64) new_nodes |> zip parents


-- Entry points

entry get_ast s =
  match Arithmetic.parse s :> opt ([](i64, Arithmetic.node))
  case #some a -> makeAST a -- makeAST2 a
  case #none -> assert false []

entry get_ast2 s =
  match Arithmetic2.parse s :> opt ([](i64, Arithmetic2.node))
  case #some a -> makeAST2 a
  case #none -> assert false []

entry parse_to_primitive s =
  get_ast s
  |> map (\(p, rule) ->
            match rule
            -- 0 stands for production
            case #production pi -> (p, 0u8, pi, -1i64, -1i64)
            -- 1 stands for terminal
            case #terminal ti (start, end) -> (p, 1u8, ti, start, end))
  |> unzip5

entry parse_to_primitive2 s =
  get_ast2 s
  |> map (\(p, rule) ->
            match rule
            -- 0 stands for production
            case #production pi -> (p, 0u8, pi, -1i64, -1i64)
            -- 1 stands for terminal
            case #terminal ti (start, end) -> (p, 1u8, ti, start, end))
  |> unzip5
