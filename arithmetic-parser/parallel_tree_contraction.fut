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

type node2 = ast_node2
type~ linear_fun = (f64, f64, f64, f64)

def compose ((pa, pb, pc, pd): linear_fun) ((va, vb, vc, vd): linear_fun) : linear_fun =
  (pa * va + pb * vc,
   pa * vb + pb * vd,
   pc * va + pd * vc,
   pc * vb + pd * vd)

def partially_apply ((a, b, c, d): linear_fun) (op: node2) (l_or_r: side) (s: f64) : linear_fun =
  -- l_or_r is the sidedness of the s label
  match op
  case #plus -> (a, b + a * s, c, d + c * s)
  case #mul -> (a * s, b, c * s, d)
  case #sub ->
    (match l_or_r
     case #L -> (-a, b + a * s, -c, d + c * s)
     case #R -> (a, b - a * s, c, d - c * s))
  case #div ->
    (match l_or_r
     case #L -> (b, a * s, d, c * s)
     case #R -> (a / s, b, c / s, d))
  case _ -> assert false (0f64, 0f64, 0f64, 0f64)

def partially_apply' ((a, b, c, d): linear_fun) (op: node2) (l_or_r: side) (s: f64) : linear_fun =
  -- l_or_r is the sidedness of the s label
  match op
  case #plus -> (a + c*s, s*d + b, c, d)
  case #mul -> (a * s, b*s, c, d)
  case #sub ->
    (match l_or_r
     case #L -> (c*s-a, d*s-b, c, d)
     case #R -> (a-c*s, b - d * s, c, d))
  case #div ->
    (match l_or_r
     case #L -> (c*s, s*d, a, b)
     case #R -> (a , b, c * s, d * s))
  case _ -> assert false (0f64, 0f64, 0f64, 0f64)

-- Full call would be: compose (partially_apply v_lin_fun ...) p_lin_fun

-- partially_apply (1, 0, 0, 1) #div #R 0.1f2 => (10.0, 0, 0, 1)
-- -- |> compose (1, 0, 0, 1) => (10.0, 0, 0, 1)

-- partially_apply (10.0, 0, 0, 1) #sub #L 1.0 => (-10.0, 10.0, -0.0, 1.0)
-- -- |> compose (1.0, 0, 0, 1.) => (-10, 10, -0.0, 1.0)

def eval2 (n: node2) (l: f64) (r: f64) : f64 =
  match n
  case #plus -> l + r
  case #mul -> l * r
  case #sub -> l - r
  case #div -> l / r
  case _ -> assert false 0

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

def make_side_arr2 [n] (tree: [n](i64, node2)) : [n]side =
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

def side_to_i64 (s: side) =
  match s
  case #L -> 0i64
  case #R -> 1i64

def side_to_sib (s: side) : side =
  match s
  case #L -> #R
  case #R -> #L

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

def get_label 'a (label_tup : (a, a)) (s: side): a =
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

def initialalize [n] 'a parents arg_arr side_arr val_arr (label_arr : *[n](a, a)) linfun_intitial =
  let linfun_arr = replicate n linfun_intitial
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
  in (linfun_arr, parents', label_arr', arg_arr')

def filter_dead_vertices [n] (parents : [n]i64) nodes side_arr arg_arr label_arr val_arr linfun_arr =
  let (alive_idxs, _) = filter (\(_, p) -> p != -1) (zip (indices parents) parents) |> unzip
  let n' = length alive_idxs
  let index_map = scatter (replicate n (-1)) alive_idxs (indices alive_idxs)
  let scat arr = scatter (replicate n' arr[0]) index_map arr
  in (scat parents, scat nodes, scat side_arr, scat arg_arr, scat label_arr, scat val_arr, scat linfun_arr)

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
  -- let arg_arr: [n * 2]u8 = scatter (replicate (n * 2) 0) (map2 (\p s -> p * 2 + (side_to_i64 s)) parents side_arr) (replicate n 1)
  let arg_arr = make_arg_arr side_arr parents
  -- let label_arr: [n * 2]i32 = replicate (n * 2) 0i32
  let label_arr: [n](i32, i32) = replicate n (0i32, 0i32)
  let val_arr: [n]i32 = map (\n -> match n case #num v -> v case _ -> i32.lowest) nodes
  -- Arg function
  let arg (args: [](u8, u8)) (v: i64): u8 = let (l,r) = args[v] in l + r
  -- Trace for animation
  let _ = a_trace nodes
  let _ = a_trace (arg_arr, parents, side_arr, val_arr, (replicate n (0, 0)), label_arr, -1i64)
  -- Initialisation step
  let (ab_arr, parents', label_arr', arg_arr') = initialalize parents arg_arr side_arr val_arr label_arr (1, 0)
  -- Filter dead nodes
  let (parents_f, nodes_f, side_arr_f, arg_arr_f, label_arr_f, val_arr_f, ab_arr_f) =
    filter_dead_vertices parents' nodes side_arr arg_arr' label_arr' val_arr ab_arr
  -- Contraction
  let final_root: i64 = -1
  let (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, final_root) =
    loop (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, final_root) = (arg_arr_f, parents_f, side_arr_f, val_arr_f, ab_arr_f, label_arr_f, final_root)
    while final_root == -1 do
      let _ = a_trace (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, final_root)
      let (parents_arr', side_arr', val_arr', ab_arr', label_update_idxs_vals) =
        map4 (\(cur_node, p, s, va) (l_L, l_R) (arg_L, arg_R) (a, b) ->
                let v_rec = {parent = p, side = s, value = va, a = a, b = b, update_idx = (-1i64,-1i64), label_update_val = i32.lowest}
                in if p >= 0
                   then match arg_L + arg_R
                        case 0 ->
                          -- Rake and Mark
                          let new_val = eval cur_node l_L l_R
                          in v_rec with value = new_val
                                   with update_idx = get_update_tup p s
                                   with label_update_val = a * new_val + b
                                   with parent = -1
                        case 1 ->
                          if arg arg_arr p == 1
                          then -- Compress
                               let (a', b') = simplify (a, b) ab_arr[p] nodes_f[p] (get_label label_arr[p] (side_to_sib s))
                               in v_rec with a = a'
                                        with b = b'
                                        with parent = parents_arr[p]
                                        with side = side_arr[p]
                          else v_rec
                        case _ -> v_rec
                   else v_rec)
             (zip4 nodes_f parents_arr side_arr val_arr)
             label_arr
             arg_arr
             ab_arr
        |> unziprec
      -- Updating arrays with left right separation
      let (update_idxs, label_update_vals) = unzip label_update_idxs_vals
      let label_arr' = update_tup_arr label_arr update_idxs label_update_vals
      let arg_arr' = update_tup_arr arg_arr update_idxs (map (const 0) update_idxs)
      -- Looking for final result root
      let final_root' =
        let tmp = scatter [-1] (tabulate (length nodes_f) (\v -> i64.bool (parents_arr'[v] == -2 && arg arg_arr' v == 0) - 1)) (iota (length nodes_f))
        in tmp[0]
      in (arg_arr', parents_arr', side_arr', val_arr', ab_arr', label_arr', final_root')
  -- Animation trace
  let _ = a_trace (arg_arr, parents_arr, side_arr, val_arr, ab_arr, label_arr, final_root)
  let (label_arr_L, label_arr_R) = unzip label_arr
  -- Final result
  let x_root =
    (match nodes_f[final_root]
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

def unziprec2 [n] (arr: [n]{parent: i64, side: side, value: f64, a: f64, b: f64, c: f64, d: f64, update_idx: (i64, i64), label_update_val: f64}) =
  map (\r -> (r.parent, r.side, r.value, (r.a, r.b, r.c, r.d), (r.update_idx, r.label_update_val))) arr
  |> unzip5

def expression_contraction2 [n] (animate_traces: bool) (tree: [n](i64, node2)) : f64 =
  -- Trace for animation
  let a_trace x = if animate_traces then trace x else x
  -- Arrays to maintain
  let (parents, nodes) = unzip tree
  let side_arr: [n]side = make_side_arr2 tree
  -- let arg_arr: [n * 2]u8 = scatter (replicate (n * 2) 0) (map2 (\p s -> p * 2 + (side_to_i64 s)) parents side_arr) (replicate n 1)
  let arg_arr = make_arg_arr side_arr parents
  -- let label_arr: [n * 2]f64 = replicate (n * 2) 0f64
  let label_arr: [n](f64, f64) = replicate n (0f64, 0f64)
  let val_arr: [n]f64 = map (\n -> match n case #num v -> v case _ -> f64.lowest) nodes
  -- Arg function
  let arg (args: [](u8, u8)) (v: i64): u8 = let (l,r) = args[v] in l + r
  -- Trace for animation
  let _ = a_trace nodes
  let _ = a_trace (arg_arr, parents, side_arr, val_arr, (replicate n (0, 0, 0, 0)), label_arr, -1i64)
  -- Initialisation step
  let (linfun_arr, parents', label_arr', arg_arr') = initialalize parents arg_arr side_arr val_arr label_arr (1f64, 0f64, 0f64, 1f64)
    -- Filter dead nodes
  let (parents_f, nodes_f, side_arr_f, arg_arr_f, label_arr_f, val_arr_f, linfun_arr_f) =
    filter_dead_vertices parents' nodes side_arr arg_arr' label_arr' val_arr linfun_arr
  -- Contraction
  let final_root: i64 = -1
  let (arg_arr, parents_arr, side_arr, val_arr, linfun_arr, label_arr, final_root) =
    loop (arg_arr, parents_arr, side_arr, val_arr, linfun_arr, label_arr, final_root) = (arg_arr_f, parents_f, side_arr_f, val_arr_f, linfun_arr_f, label_arr_f, final_root)
    while final_root == -1 do
      let _ = a_trace (arg_arr, parents_arr, side_arr, val_arr, linfun_arr, label_arr, final_root)
      let (parents_arr', side_arr', val_arr', linfun_arr', label_update_idxs_vals) =
        map4 (\(cur_node, p, s, va) (l_L, l_R) (arg_L, arg_R) (a, b, c, d) ->
                let v_rec = {parent = p, side = s, value = va, a = a, b = b, c = c, d = d, update_idx = (-1i64, -1i64), label_update_val = f64.lowest}
                in if p >= 0
                   then match arg_L + arg_R
                        case 0 ->
                          -- Rake and Mark
                          let new_val = eval2 cur_node l_L l_R
                          in v_rec with value = new_val
                                   with update_idx = get_update_tup p s
                                   with label_update_val = (a * new_val + b) / (c * new_val + d)
                                   with parent = -1
                        case 1 ->
                          if arg arg_arr p == 1
                          then -- Compress
                            let (a', b', c', d') =
                              partially_apply' (a, b, c, d) nodes_f[p] (side_to_sib s) (get_label label_arr[p] (side_to_sib s))
                              |> compose linfun_arr[p]     
                            in v_rec with a = a'
                                    with b = b'
                                    with c = c'
                                    with d = d'
                                    with parent = parents_arr[p]
                                    with side = side_arr[p]
                          else v_rec
                        case _ -> v_rec
                   else v_rec)
             (zip4 nodes_f parents_arr side_arr val_arr)
             label_arr
             arg_arr
             linfun_arr
        |> unziprec2
      -- Updating arrays with left right separation
      let (update_idxs, label_update_vals) = unzip label_update_idxs_vals
      let label_arr' = update_tup_arr label_arr update_idxs label_update_vals
      let arg_arr' = update_tup_arr arg_arr update_idxs (map (const 0) update_idxs)
      -- Looking for final result root
      let final_root' =
        let tmp = scatter [-1] (tabulate (length nodes_f) (\v -> i64.bool (parents_arr'[v] == -2 && arg arg_arr' v == 0) - 1)) (iota (length nodes_f))
        in tmp[0]
      in (arg_arr', parents_arr', side_arr', val_arr', linfun_arr', label_arr', final_root')
  -- Animation trace
  let _ = a_trace (arg_arr, parents_arr, side_arr, val_arr, linfun_arr, label_arr, final_root)
  -- Final result
  let (label_arr_L, label_arr_R) = unzip label_arr
  let x_root =
    (match nodes_f[final_root]
     case #plus -> label_arr_L[final_root] + label_arr_R[final_root]
     case #mul -> label_arr_L[final_root] * label_arr_R[final_root]
     case #sub -> label_arr_L[final_root] - label_arr_R[final_root]
     case #div -> label_arr_L[final_root] / label_arr_R[final_root]
     case #num v -> v
     case _ -> assert false f64.lowest)
  let (a, b, c, d) = linfun_arr[final_root]
  in (a * x_root + b) / (c * x_root + d)

def make_tree_root_minus_two2 [n] (tree: [n](i64, node2)) : [n](i64, node2) =
  map2 (\(p, n) i -> if p == i then (-2, n) else (p, n)) tree (indices tree)

entry parse_and_evaluate_base2 (s: []u8) (animate_traces: bool) =
  get_ast2 s
  |> makeActualAST2 s
  |> map (\(p, n_opt) -> (p, from_opt (#num f64.lowest) n_opt))
  |> make_tree_root_minus_two2
  |> expression_contraction2 animate_traces

entry parse_and_evaluate2 (s: []u8) = parse_and_evaluate_base2 s false

entry parse_and_evaluate_animate_trace2 (s: []u8) = parse_and_evaluate_base2 s true