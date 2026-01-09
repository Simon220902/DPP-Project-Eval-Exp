import "lib/github.com/diku-dk/containers/opt"
import "arithmetic"

type change = (i64, i64, i64)

-- (v, p(v), p(p(v)))

-- Given a node id, figure out if we could exchange parent pointers
def makeChange ((tree: [](i64, parser.node u8 u8))) (v_idx: i64) : opt change =
  let (p_idx, rule) = tree[v_idx]
  in match rule
     case #production _ -> #none
     case #terminal _ _ ->
       let (pp_idx, p_rule) = tree[p_idx]
       in match p_rule
          case #production _ -> #some (v_idx, p_idx, pp_idx)
          case #terminal _ _ -> #none

-- Get all potential changes
def getChanges ((tree: [](i64, parser.node u8 u8))) : []change =
  map (makeChange tree) (indices tree)
  |> map (from_opt (-1, -1, -1))
  |> filter (!= (-1, -1, -1))

-- reduce_by_index new parent indices into tree
-- operator terminals always win
def applyChanges [n] [m] (tree: [n](i64, parser.node u8 u8)) (changes: [m]change) : [n](i64, parser.node u8 u8) =
  -- Find the changes that should be applied
  let ne = (-1, -1, -1)
  let (_, pis, _) = unzip3 changes
  let dest = replicate n ne
  let changes' =
    reduce_by_index dest
                    (\(a, pa, ppa) (b, pb, ppb) ->
                       -- if a.p == b.p
                       --   if a is operator   write a
                       --   else               write b
                       -- else
                       --   write a
                       if (a == -1)
                       then (b, pb, ppb)
                       else if (b == -1)
                       then (a, pa, ppa)
                       else if pa == pb
                       then let (_, rule) = tree[a]
                            in match rule
                               case #production _ -> (b, pb, ppb)
                               case #terminal ti _ ->
                                 if (ti == 4) || (ti == 5) || (ti == 6) || (ti == 7)
                                 then -- Operators (sensitive to the precise values from the parser)
                                      (a, pa, ppa)
                                 else (b, pb, ppb)
                       else (a, pa, ppa))
                    ne
                    pis
                    changes
  let changes' = filter (\(v, _, _) -> v != -1) changes'
  -- if pi == ppi then it is a root
  -- In this case, we want to update
  -- then i should have i as parent
  -- and pi should have i as parent
  let (changes1, changes2) =
    map (\(i, pi, ppi) ->
           if pi == ppi
           then ((pi, i), (i, i))
           else ((pi, i), (i, ppi)))
        changes'
    |> unzip
  let (is1, vs1) = unzip changes1
  let (is2, vs2) = unzip changes2
  -- Scatter into the tree
  let (parent_indices, nodes) = unzip tree
  let parent_indices = scatter (scatter (copy parent_indices) is1 vs1) is2 vs2
  in zip parent_indices nodes

def makeAST (tree: [](i64, parser.node u8 u8)) : [](i64, parser.node u8 u8) =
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
  let (_, tree) =
    loop (changes, tree) while length changes != 0 do
      let tree' = applyChanges tree changes
      let changes' = getChanges tree'
      in (changes', tree')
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
            (aoa_shp: [m]i64) (zero: t)     -- aoa_shp=[0,3,1,0,4,2,0]
            (aoa_val: [m]t)  
          : ([m]i64, []t) =                 -- aoa_val=[1,1,1,1,1,1,1]
  let shp_rot = map (\i->if i==0 then 0     -- shp_rot=[0,0,3,1,0,4,2]
                         else aoa_shp[i-1]
                    ) (iota m)
  let shp_scn = scan (+) 0 shp_rot          -- shp_scn=[0,0,3,4,4,8,10]
  let aoa_len = if m == 0 then 0i64         --aoa_len = 10
                else shp_scn[m-1]+aoa_shp[m-1]
  let shp_ind = map2 (\shp ind ->           -- shp_ind= 
                       if shp==0 then -1i64 --  [-1,0,3,-1,4,8,-1]
                       else ind     -- scatter
                     ) aoa_shp shp_scn      --   [0,0,0,0,0,0,0,0,0,0]
  let r = scatter (replicate aoa_len zero)  --   [-1,0,3,-1,4,8,-1]
             shp_ind aoa_val                --   [1,1,1,1,1,1,1]
  in (shp_scn, r)                           -- r = [1,0,0,1,1,0,0,0,1,0]

def sgmScan 't [n] (op: t->t->t) (ne: t) 
                   (flg : [n]bool) (arr : [n]t) : [n]t =
  let flgs_vals =
    zip flg arr |>
    scan ( \ (f1, x1) (f2, x2) -> 
            let f = f1 || f2
            in  if f2 then (f, x2)
                else (f, op x1 x2) 
         ) (false,ne)
  let (_, vals) = unzip flgs_vals
  in vals
-- Beginning of flattening helpers



-- #var (i64, i64) is due to Futhark not letting me put #var []u8, this is probably what we would want in the end, but this must suffice for now! (or we should have some vtable thing?)
type ast_node = #plus | #sub | #mul | #div | #num i32 | #var (i64, i64)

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

def string_to_ast_node [n] (s: [n]u8) : opt ast_node =
  if n == 1
  then -- An operator or a single digit number
       match s[0]
       case '+' -> #some #plus
       case '-' -> #some #sub
       case '*' -> #some #mul
       case '/' -> #some #div
       case c ->
         if is_digit c
         then #some (#num (dtoi c))
         else #none
  else #some (#num (atoi s))

-- #none -- Definitely a number

-- assumes: tree has no element (_, #production _)
def makeActualAST (s: []u8) (tree: [](i64, parser.node u8 u8)) : [](i64, opt ast_node) =
  -- Terminal Encoding:
  -- T "num": 0
  -- T "var": 1
  -- TLit "(": 2
  -- TLit ")": 3
  -- TLit "*": 4
  -- TLit "+": 5
  -- TLit "-": 6
  -- TLit "/": 7
  -- T "ignore": 8
  let (parents, concrete_nodes) = unzip tree
  let ready_nodes =
    map (\n ->
           match n
           case #production _ -> #none
           -- iota (-1) fails at runtime, this is dangerous, but on-purpose as we should not have any production nodes when this is called
           case #terminal 5 _ -> #some (#plus)
           -- sensitive to alpacc's terminal encoding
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
  --     map2 (\siota d -> map (\i -> d * 10 ** i) siota) iotas digits
  --   let nums = map (reduce (+) 0) scaled_digits
  --   in map (\n -> #some (#num n)) nums
  -- End of nested parallelism
  
  -- Beginning of flattened version
  let n = reduce (+) 0 length_of_strings
  let m = length length_of_strings
  let (B1, iF) = mkFlagArray length_of_strings 0 (indices start_indices) -- :> ([m]i64, [n]i64)
  let F = (mkFlagArray length_of_strings false (map (const true) start_indices)).1 :> [n]bool --(replicate m true)).1 :> [n]bool
  let II1 = sgmScan (+) 0 F (iF :> [n]i64)
  let II2 = map2 (\i sgm -> i - B1[sgm]) (iota n) II1
  -- Flattening rules from "L3and4-irreg-flattening.pdf"
  let iotas = II2 -- map iota (slide 54)
  let strings = map2 (\ sgmind i -> start_indices[sgmind] + i) II1 iotas -- scalar variant to outer map (slide 81)
  let new_nodes = 
    let digits = -- clean map in map
      strings
      |> map (\i -> let c = s[i] in if is_digit c then dtoi c else if c == '-' then (-1) else i32.highest)
    let scaled_digits = -- scalar variant to outer map (slide 81)
      let digits_start_indices = exscan (+) 0 length_of_strings
      in map2 (\ sgmind i ->
                let sign = if digits[digits_start_indices[sgmind]] == (-1) then if i == 0 then 0 else -1 else 1
                let digit = digits[digits_start_indices[sgmind] + i]
                let power =
                  if digits[digits_start_indices[sgmind]] == (-1) && i == 0 then 0
                  else length_of_strings[sgmind] - i - 1
                in sign * digit * 10 ** (i32.i64 power)) II1 iotas
    let _ = trace(scaled_digits)
      -- Doesn't handle prefix-minus correctly e.g.
      -- [2]> let s = "-1234" in makeActualAST s (get_ast s)
      -- [(0, #some (#num -8766))]

    let nums = -- reduce inside map, but "cheating" via. histogram (slide 77) (don't know if it is the most efficient?)
      hist (+) 0 m II1 scaled_digits
    in map (\n -> #some (#num n)) nums
  -- End of flattened version
  in scatter ready_nodes (num_nodes_original_indices :> [m]i64) new_nodes |> zip parents

-- Entry points

entry get_ast s =
  match parse s
  case #some a -> makeAST a
  case #none -> []

entry parse_to_primitive s =
  get_ast s
  |> map (\(p, rule) ->
            match rule
            case #production pi -> (p, 0u8, pi, -1i64, -1i64)
            -- 0 stands for production
            case #terminal ti (start, end) -> (p, 1u8, ti, start, end))
  |> -- 1 stands for terminal
     unzip5

-- entry parse_to_AST_primitive s =
--   let (parents, nodesopt) =
--     get_ast s
--     |> makeActualAST s
--     |> unzip
