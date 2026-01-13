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
  case #plus -> (pa * va, pa * (s + vb) + pb)
  case #mul -> (pa * va * s, (pa * s * vb) + pb)
  case _ -> assert false (1, 0)

def eval (n: node) (l: i32) (r: i32) : i32 =
  match n
  case #plus -> l + r
  case #mul -> l * r
  case _ -> assert false 0

-- Preconditions:
-- - The root of the tree has -2 as parent.
def make_side_arr [n] (tree: [n](i64, node)) : [n]side =
  let (parents, _) = unzip tree
  let idxs = indices tree
  let left_right_tuples =
    reduce_by_index (replicate n (i64.highest, i64.lowest))
                    (\(a1, a2) (b1, b2) -> (i64.min a1 b1, i64.max a2 b2))
                    (i64.highest, i64.lowest)
                    parents
                    (map (\i -> (i, i)) idxs)
  in map2 (\idx p_idx ->
             if p_idx < 0
             then #L
             else if left_right_tuples[p_idx].0 == idx
             then #L
             else #R)
          idxs
          parents

def make_arg_arr [n] (side_arr: [n]side) (parents: [n]i64) : [n](u8, u8) =
  let (parents_L, parents_R) =
    map2 (\p s ->
            match s
            case #L -> (p, -1)
            case #R -> (-1, p))
         parents
         side_arr
    |> unzip
  let arg_helper p_arr = scatter (replicate n 0) p_arr (replicate n 1)
  in zip (arg_helper parents_L) (arg_helper parents_R)

def side_to_i64 (s: side) =
  match s
  case #L -> 0i64
  case #R -> 1i64

def side_to_sib (s: side) : side =
  match s
  case #L -> #R
  case #R -> #L

def get_label (label_tup : (i32, i32)) (s: side): i32 =
  match s
  case #L -> label_tup.0
  case #R -> label_tup.1

def get_update_tup (index : i64) (s: side) : (i64, i64) = 
  match s
  case #L -> (index, -1)
  case #R -> (-1, index)

def update_tup_arr 'a [n] (arr : *[n](a, a)) (update_idxs: [n](i64, i64)) (new_vals: [n]a) =
  let (L_arr, R_arr) = unzip arr
  let (idxs_L, idxs_R) = unzip update_idxs
  in zip (scatter L_arr idxs_L new_vals) (scatter (copy R_arr) idxs_R new_vals)

def unziprec [n] (arr: [n]{parent: i64, side: side, value: i32, a: i32, b: i32, update_idx: (i64, i64), label_update_val: i32}) =
  map (\r -> (r.parent, r.side, r.value, (r.a, r.b), (r.update_idx, r.label_update_val))) arr
  |> unzip5

-- Preconditions:
-- - The root of the tree has -2 as parent.
def expression_contraction [n] (animate_traces: bool) (tree: [n](i64, node)) : i32 =
  -- Trace for animation
  let a_trace x = if animate_traces then trace x else x
  -- Arrays to maintain
  let (parents, nodes) = unzip tree
  let side_arr: [n]side = make_side_arr tree
  let arg_arr = make_arg_arr side_arr parents
  let label_arr: [n](i32, i32) = replicate n (0i32, 0i32)
  let val_arr: [n]i32 = map (\n -> match n case #num v -> v case _ -> i32.lowest) nodes
  -- Arg function
  let arg (args: [](u8, u8)) (v: i64): u8 = let (l,r) = args[v] in l + r
  -- Trace for animation
  let _ = a_trace nodes
  let _ = a_trace (arg_arr, parents, side_arr, val_arr, (replicate n (0, 0)), label_arr, -1i64)
  -- Initialisation step
  let ab_arr = replicate n (1, 0)
  let parents' = map2 (\(arg_L, arg_R) p -> if arg_L + arg_R == 0 && p != -2 then -1 else p) arg_arr parents
  let (update_idxs, label_update_vals) =
    map4 (\(arg_L, arg_R) p s v ->
            if arg_L + arg_R == 0
            then (get_update_tup p s, v)
            else ((-1, -1), v))
         arg_arr
         parents
         side_arr
         val_arr
    |> unzip
  let label_arr' = update_tup_arr label_arr update_idxs label_update_vals
  let arg_arr' = update_tup_arr (copy arg_arr) update_idxs (map (const 0u8) update_idxs)
  -- Contraction
  let final_root: i64 = -1
  let (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, final_root) =
    loop (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, final_root) = (arg_arr', parents', side_arr, val_arr, ab_arr, label_arr', final_root)
    while final_root == -1 do
      let _ = a_trace (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, final_root)
      let (parents_arr', side_arr', val_arr', ab_arr', label_update_idxs_vals) =
        map4 (\(v, p, s, va) (l_L, l_R) (arg_L, arg_R) (a, b) ->
                let v_rec = {parent = p, side = s, value = va, a = a, b = b, update_idx = (-1i64, -1i64), label_update_val = i32.lowest}
                in if p >= 0
                   then match arg_L + arg_R
                        case 0 ->
                          -- Rake and Mark
                          let new_val = eval nodes[v] l_L l_R
                          in v_rec with value = new_val
                                   with update_idx = get_update_tup p s
                                   with label_update_val = a * new_val + b
                                   with parent = -1
                        case 1 ->
                          if arg arg_arr p == 1
                          then -- Compress
                               let (a', b') = simplify (a, b) ab_arr[p] nodes[p] (get_label label_arr[p] (side_to_sib s))
                               in v_rec with a = a'
                                        with b = b'
                                        with parent = parents_arr[p]
                                        with side = side_arr[p]
                          else v_rec
                        case _ -> v_rec
                   else v_rec)
             (zip4 (iota n) parents_arr side_arr val_arr)
             label_arr
             arg_arr
             ab_arr
        |> unziprec
      -- Updating arrays with left right separation
      let (update_idxs, label_update_vals) = unzip label_update_idxs_vals
      let label_arr' = update_tup_arr label_arr update_idxs label_update_vals
      let arg_arr' = update_tup_arr arg_arr update_idxs (replicate n 0)
      -- Looking for final result root
      let final_root' =
        let tmp = scatter [-1] (map2 (\p (arg_L, arg_R) -> i64.bool (p == -2 && arg_L + arg_R == 0) - 1) parents_arr' arg_arr') (indices nodes)
        in tmp[0]
      in (arg_arr', parents_arr', side_arr', val_arr', ab_arr', label_arr', final_root')
  -- Animation trace
  let _ = a_trace (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, final_root)
  -- Final result
  let (label_arr_L, label_arr_R) = unzip label_arr
  let x_root =
    (match nodes[final_root]
     case #plus -> label_arr_L[final_root] + label_arr_R[final_root]
     case #mul -> label_arr_L[final_root] * label_arr_R[final_root]
     case #num v -> v
     case _ -> assert false i32.lowest)
  let (a, b) = ab_arr[final_root]
  in a * x_root + b

entry parse_and_evaluate_base (s: []u8) (animate_traces: bool) =
  get_ast s
  |> makeActualAST s
  |> map (\(p, n_opt) -> (p, from_opt (#num 0) n_opt))
  |> make_tree_root_minus_two
  |> expression_contraction animate_traces

entry parse_and_evaluate (s: []u8) = parse_and_evaluate_base s false

entry parse_and_evaluate_animate_trace (s: []u8) = parse_and_evaluate_base s true
