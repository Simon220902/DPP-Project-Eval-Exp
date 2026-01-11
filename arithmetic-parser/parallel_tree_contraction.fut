import "lib/github.com/diku-dk/containers/opt"
import "arithmetic"
import "arithmetic_program"

type node = ast_node

-- Root is #L by default

type side = #L | #R

def make_tree_root_minus_two [n] (tree: [n](i64, node)) : [n](i64, node) =
  map2 (\(p, n) i -> if p == i then (-2, n) else (p, n)) tree (indices tree)

def simplify ((va, vb): (i32, i32)) ((pa, pb): (i32, i32)) (n: node) (s: i32) : (i32, i32) =
  match n
  case #plus -> (pa * va, pa * (s + vb + pb))
  case #mul -> (pa * va * s, pa * (vb + pb))
  case _ -> assert false (1, 0)

def eval (n: node) (l: i32) (r: i32) : i32 =
  match n
  case #plus -> l + r
  case #mul -> l * r
  case _ -> assert false 0

-- Preconditions:
-- - The root of the tree has -2 as parent.
def make_side_and_arg_arr [n] (tree: [n](i64, node)) : ([n]side, [n * 2]u8) =
  let (parents, _) = unzip tree
  let idxs = indices tree
  let left_right_tuples =
    reduce_by_index (replicate n (i64.highest, i64.lowest))
                    (\(a1, a2) (b1, b2) -> (i64.min a1 b1, i64.max a2 b2))
                    (i64.highest, i64.lowest)
                    parents
                    (map (\i -> (i, i)) idxs)
  in ( map2 (\idx p_idx ->
               if p_idx < 0
               then #L
               else if left_right_tuples[p_idx].0 == idx
               then #L
               else #R)
            idxs
            parents
     , map (\(l, r) ->
              [ 1 - u8.bool (l == i64.highest)
              , 1 - u8.bool (r == i64.lowest)
              ])
           left_right_tuples
       |> flatten
     )

def side_to_i64 (s: side) =
  match s
  case #L -> 0i64
  case #R -> 1i64

def side_to_sib (s: side) : side =
  match s
  case #L -> #R
  case #R -> #L

-- Preconditions:
-- - The root of the tree has -2 as parent.
def expression_contraction [n] (tree: [n](i64, node)) : i32 =
  -- Arrays to maintain
  let (parents, nodes) = unzip tree
  let (side_arr, arg_arr): ([n]side, [n * 2]u8) = make_side_and_arg_arr tree
  let label_arr: [n * 2]i32 = replicate (n * 2) 0i32
  let val_arr: [n]i32 = map (\n -> match n case #num v -> v case _ -> i32.lowest) nodes
  let arg (args: []u8) (v: i64): u8 = args[2 * v] + args[2 * v + 1]
  -- Initialisation
  let ab_arr = replicate n (1, 0)
  -- tabulate n (\i -> if (arg arg_arr i) == 0 then (0, 0) else (1, 0))

  let (label_arr', arg_arr') =
    let (update_idxs, label_update_vals) =
      filter (\i -> arg arg_arr i == 0) (indices tree)
      |> map (\i -> (2 * parents[i] + side_to_i64 side_arr[i], val_arr[i]))
      |> unzip
    in (scatter (copy label_arr) update_idxs label_update_vals, scatter (copy arg_arr) update_idxs (map (const 0u8) update_idxs))
  let parents' = map (\i -> if arg arg_arr i == 0 && parents[i] != -2 then -1 else parents[i]) (indices tree)
  -- We use the old arg_arr on purpose
  -- Contraction
  let real_roots = filter (\v -> parents'[v] == -2 && arg arg_arr' v == 0) (iota n)
  let (_arg_arr, _parents_arr, _side_arr, _val_arr, ab_arr, label_arr, real_roots) =
    loop (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, real_roots) = (arg_arr', parents', side_arr, val_arr, ab_arr, label_arr', real_roots)
    while length real_roots == 0 do
      let parents_arr' =
        map (\v ->
               if parents_arr[v] >= 0
               then match arg arg_arr v
                    case 0 -> -1
                    case 1 ->
                      if arg arg_arr parents_arr[v] == 1
                      then parents_arr[parents_arr[v]]
                      else parents_arr[v]
                    case _ -> parents_arr[v]
               else parents_arr[v])
            (iota n)
      let side_arr' =
        map (\v ->
               if parents_arr[v] >= 0
               then match arg arg_arr v
                    case 1 ->
                      if arg arg_arr parents_arr[v] == 1
                      then side_arr[parents_arr[v]]
                      else side_arr[v]
                    case _ -> side_arr[v]
               else side_arr[v])
            (iota n)
      let val_arr' =
        map (\v ->
               if parents_arr[v] >= 0
               then match arg arg_arr v
                    case 0 -> eval nodes[v] label_arr[2 * v + 0] label_arr[2 * v + 1]
                    case _ -> val_arr[v]
               else val_arr[v])
            (iota n)
      let ab_arr' =
        map (\v ->
               if parents_arr[v] >= 0
               then match arg arg_arr v
                    case 1 ->
                      if arg arg_arr parents_arr[v] == 1
                      then simplify ab_arr[v] ab_arr[parents_arr[v]] nodes[parents_arr[v]] label_arr[2 * parents_arr[v] + side_to_i64 (side_to_sib side_arr[v])]
                      else ab_arr[v]
                    case _ -> ab_arr[v]
               else ab_arr[v])
            (iota n)
      let label_arr' =
        let (label_update_idxs, label_update_vals) =
          map (\v ->
                 if parents_arr[v] >= 0
                 then match arg arg_arr v
                      case 0 ->
                        ( 2 * parents_arr[v] + side_to_i64 side_arr[v]
                        , let (a, b) = ab_arr[v] in a * val_arr'[v] + b
                        )
                      -- this needs to be the updated val_arr[v]
                      case _ -> (-1, i32.lowest)
                 else (-1, i32.lowest))
              (iota n)
          |> unzip
        in scatter label_arr label_update_idxs label_update_vals
      let arg_arr' =
        let arg_update_idxs =
          -- we only set things to zero
          map (\v ->
                 if parents_arr[v] >= 0
                 then match arg arg_arr v
                      case 0 -> 2 * parents_arr[v] + side_to_i64 side_arr[v]
                      case _ -> -1
                 else -1)
              (iota n)
        in scatter arg_arr arg_update_idxs (replicate n 0)
      let real_roots' = filter (\v -> parents_arr'[v] == -2 && arg arg_arr' v == 0) (iota n)
      in (arg_arr', parents_arr', side_arr', val_arr', ab_arr', label_arr', real_roots')
  -- Final result
  in if length real_roots == 1
     then let root = real_roots[0]
          let x_root =
            (match nodes[root]
             case #plus -> label_arr[2 * root] + label_arr[2 * root + 1]
             case #mul -> label_arr[2 * root] * label_arr[2 * root + 1]
             case #num v -> v
             case _ -> assert false i32.lowest)
          let (a, b) = ab_arr[root]
          in a * x_root + b
     else assert false 0

def unziprec [n] (arr: [n]{parent: i64, side: side, value: i32, a: i32, b: i32, update_idx: i64, label_update_val: i32}) =
  map (\r -> (r.parent, r.side, r.value, (r.a, r.b), (r.update_idx, r.label_update_val))) arr -- is this recognized by the compiler to be a O(1) operation?
  |> unzip5

-- Preconditions:
-- - The root of the tree has -2 as parent.
def expression_contraction' [n] (tree: [n](i64, node)) : i32 =
  -- Arrays to maintain
  let (parents, nodes) = unzip tree
  let (side_arr, arg_arr): ([n]side, [n * 2]u8) = make_side_and_arg_arr tree
  let label_arr: [n * 2]i32 = replicate (n * 2) 0i32
  let val_arr: [n]i32 = map (\n -> match n case #num v -> v case _ -> i32.lowest) nodes
  let arg (args: []u8) (v: i64): u8 = args[2 * v] + args[2 * v + 1]
  -- Initialisation
  let ab_arr = replicate n (1, 0)
  let (label_arr', arg_arr') =
    let (update_idxs, label_update_vals) =
      filter (\i -> arg arg_arr i == 0) (indices tree)
      |> map (\i -> (2 * parents[i] + side_to_i64 side_arr[i], val_arr[i]))
      |> unzip
    in (scatter (copy label_arr) update_idxs label_update_vals, scatter (copy arg_arr) update_idxs (map (const 0u8) update_idxs))
  let parents' = map (\i -> if arg arg_arr i == 0 && parents[i] != -2 then -1 else parents[i]) (indices tree)
  -- We use the old arg_arr on purpose
  -- Contraction
  let real_roots = filter (\v -> parents'[v] == -2 && arg arg_arr' v == 0) (iota n)
  let (_arg_arr, _parents_arr, _side_arr, _val_arr, ab_arr, label_arr, real_roots) =
    loop (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, real_roots) = (arg_arr', parents', side_arr, val_arr, ab_arr, label_arr', real_roots)
    while length real_roots == 0 do
      let (parents_arr', side_arr', val_arr', ab_arr', label_update_idxs_vals) =
        map (\v ->
               let v_rec = {parent = parents_arr[v], side = side_arr[v], value = val_arr[v], a = ab_arr[v].0, b = ab_arr[v].1, update_idx = -1i64, label_update_val = i32.lowest}
               in if v_rec.parent >= 0
                  then match arg arg_arr v
                       case 0 ->
                         let new_val = eval nodes[v] label_arr[2 * v + 0] label_arr[2 * v + 1]
                         in v_rec with value = new_val
                                  with update_idx = 2 * v_rec.parent + side_to_i64 v_rec.side
                                  with label_update_val = v_rec.a * new_val + v_rec.b
                                  with parent = -1
                       case 1 ->
                         if arg arg_arr v_rec.parent == 1
                         then let (a', b') = simplify (v_rec.a, v_rec.b) ab_arr[v_rec.parent] nodes[v_rec.parent] label_arr[2 * v_rec.parent + side_to_i64 (side_to_sib v_rec.side)]
                              in v_rec with a = a'
                                       with b = b'
                                       with parent = parents_arr[v_rec.parent]
                         else v_rec
                       case _ -> v_rec
                  else v_rec)
            (iota n)
        |> unziprec
      let (update_idxs, label_update_vals) = unzip label_update_idxs_vals
      let label_arr' = scatter label_arr update_idxs label_update_vals
      let arg_arr' = scatter arg_arr update_idxs (replicate n 0)
      let real_roots' = filter (\v -> parents_arr'[v] == -2 && arg arg_arr' v == 0) (iota n)
      in (arg_arr', parents_arr', side_arr', val_arr', ab_arr', label_arr', real_roots')
  -- Final result
  in if length real_roots == 1
     then let root = real_roots[0]
          let x_root =
            (match nodes[root]
             case #plus -> label_arr[2 * root] + label_arr[2 * root + 1]
             case #mul -> label_arr[2 * root] * label_arr[2 * root + 1]
             case #num v -> v
             case _ -> assert false i32.lowest)
          let (a, b) = ab_arr[root]
          in a * x_root + b
     else assert false 0

entry parse_and_evaluate (s: []u8) =
  get_ast s
  |> makeActualAST s
  |> map (\(p, n_opt) -> (p, from_opt (#num 0) n_opt))
  |> make_tree_root_minus_two
  |> expression_contraction'

-- This example goes wrong:
-- parse_and_evaluate "(1 + (2 * 3)) + (4 * (5 + 6 + 7))"
