import "lib/github.com/diku-dk/containers/opt"
import "arithmetic"

type change = (i64, i64, i64) -- (v, p(v), p(p(v)))

-- Given a node id, figure out if we could exchange parent pointers
def makeChange ((tree : [](i64, parser.node u8 u8))) (v_idx : i64) : opt change =
  let (p_idx, rule) = tree[v_idx] in
  match rule
  case #production _ -> #none
  case #terminal _ _ ->
    let (pp_idx, p_rule) = tree[p_idx] in
    match p_rule
    case #production _ -> #some (v_idx, p_idx, pp_idx)
    case #terminal _ _ -> #none

-- Get all potential changes
def getChanges ((tree : [](i64, parser.node u8 u8))) : []change =
  map (makeChange tree) (indices tree)
  |> map (from_opt (-1, -1, -1))
  |> filter (!= (-1, -1, -1))

-- reduce_by_index new parent indices into tree
-- operator terminals always win
def applyChanges [n] [m] (tree : [n](i64, parser.node u8 u8)) (changes: [m]change) : [n](i64, parser.node u8 u8) =
  -- Find the changes that should be applied
  let ne = (-1, -1, -1)
  let (_, pis, _) = unzip3 changes
  let dest = replicate n ne
  let changes' =
    reduce_by_index dest (\(a, pa, ppa) (b, pb, ppb) -> 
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
      then
        let (_, rule) = tree[a] in
        match rule
        case #production _ -> (b, pb, ppb)
        case #terminal ti _ ->
          if (ti == 4) || (ti == 5) || (ti == 6) || (ti == 7) -- Operators (sensitive to the precise values from the parser)
          then (a, pa, ppa)
          else (b, pb, ppb)
      else (a, pa, ppa)
    ) ne pis changes
  
  let changes' = filter (\(v, _, _) -> v != -1) changes'
  -- if pi == ppi then it is a root
  -- In this case, we want to update
  -- then i should have i as parent
  -- and pi should have i as parent
  let (changes1, changes2) = 
    map (\(i, pi, ppi) -> 
      if pi == ppi
      then ((pi, i), (i, i))
      else ((pi, i), (i, ppi))
    ) changes' |> unzip
  let (is1, vs1) = unzip changes1
  let (is2, vs2) = unzip changes2
  -- Scatter into the tree
  let (parent_indices, nodes) = unzip tree
  let parent_indices = scatter (scatter (copy parent_indices) is1 vs1) is2 vs2
  in zip parent_indices nodes


def makeAST (tree : [](i64, parser.node u8 u8)) : [](i64, parser.node u8 u8) =
  let tree = map (\(pi, n) ->
    match n
    case #production _ -> (pi, n)
    case #terminal ni _ -> 
      if ni == 2 || ni == 3 
      then (pi, #production 0)
      else (pi, n)) tree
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
      case #terminal _ _ -> true
    ) (indices tree)
  let index_map = scatter (replicate (length tree) (-1)) terminal_indices (indices terminal_indices) in
  map (\i ->
    let (pi, node) = tree[i] in
    (index_map[pi], node)
  ) terminal_indices

entry parse_to_primitive s =
  -- #none | #some [](i64, #production u8 | #terminal u8 (i64, i64))
  (match parse s
  case #some a ->
    let ast = makeAST a in
    map (\ (p, rule) ->
          match rule
          case #production pi -> (p, 0u8, pi, -1i64, -1i64) -- 0 stands for production
          case #terminal ti (start, end) -> (p, 1u8, ti, start, end)  -- 1 stands for terminal
        ) ast
  case #none -> [])
  |> unzip5