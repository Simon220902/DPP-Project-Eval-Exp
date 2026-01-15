import "../arithmetic-parser/lib/github.com/diku-dk/containers/opt"
import "../arithmetic-parser/arithmetic_program"
import "../arithmetic-parser/parallel_tree_contraction"
module Arithmetic = {
  import "../arithmetic-parser/arithmetic"
  let parse = parse
  type node = parser.node u8 u8
}
module Arithmetic2 = {
  import "../arithmetic-parser/arithmetic2"
  let parse = parse
  type node = parser.node u8 u8
}

entry parse_expression s = 
    match Arithmetic2.parse s :> opt ([](i64, Arithmetic2.node))
    case #some a -> a
    case #none -> assert false []

entry parse_expression1 s = 
    match Arithmetic.parse s :> opt ([](i64, Arithmetic.node))
    case #some a -> a
    case #none -> assert false []

entry parse_raw_cst = makeAST2
entry generate_ast = makeActualAST2
entry evaluate_tree = expression_contraction2 false

entry parse_raw_cst1 = makeAST
entry generate_ast1 = makeActualAST
entry evaluate_tree1 = expression_contraction false

-- Benchmark the alpacc parser
-- ==
-- entry: parse_expression
-- notest compiled input @ data/10.in
-- notest compiled input @ data/100.in
-- notest compiled input @ data/1k.in
-- notest compiled input @ data/10k.in
-- notest compiled input @ data/100k.in
-- notest compiled input @ data/1mil.in
-- notest compiled input @ data/5mil.in

-- Benchmark the alpacc parser1
-- ==
-- entry: parse_expression1
-- notest compiled input @ data/10_first.in
-- notest compiled input @ data/100_first.in
-- notest compiled input @ data/1k_first.in
-- notest compiled input @ data/10k_first.in
-- notest compiled input @ data/100k_first.in
-- notest compiled input @ data/1mil_first.in
-- notest compiled input @ data/5mil_first.in

entry load_raw_cst = parse_expression
entry load_raw_cst1 = parse_expression1

-- Benchmark CST simplification
-- ==
-- entry: parse_raw_cst
-- notest script input { load_raw_cst ($loaddata "data/10.in") }
-- notest script input { load_raw_cst ($loaddata "data/100.in") }
-- notest script input { load_raw_cst ($loaddata "data/1k.in") }
-- notest script input { load_raw_cst ($loaddata "data/10k.in") }
-- notest script input { load_raw_cst ($loaddata "data/100k.in") }
-- notest script input { load_raw_cst ($loaddata "data/1mil.in") }
-- notest script input { load_raw_cst ($loaddata "data/5mil.in") }

-- Benchmark CST simplification1
-- ==
-- entry: parse_raw_cst1
-- notest script input { load_raw_cst1 ($loaddata "data/10_first.in") }
-- notest script input { load_raw_cst1 ($loaddata "data/100_first.in") }
-- notest script input { load_raw_cst1 ($loaddata "data/1k_first.in") }
-- notest script input { load_raw_cst1 ($loaddata "data/10k_first.in") }
-- notest script input { load_raw_cst1 ($loaddata "data/100k_first.in") }
-- notest script input { load_raw_cst1 ($loaddata "data/1mil_first.in") }
-- notest script input { load_raw_cst1 ($loaddata "data/5mil_first.in") }

entry load_cst expression =
    let cst_raw = parse_expression expression in
    let cst = parse_raw_cst cst_raw in
    (expression, cst)

entry load_cst1 expression =
    let cst_raw = parse_expression1 expression in 
    let cst = parse_raw_cst1 cst_raw in 
    (expression, cst)

-- Benchmark AST generation
-- ==
-- entry: generate_ast
-- notest script input { load_cst ($loaddata "data/10.in") }
-- notest script input { load_cst ($loaddata "data/100.in") }
-- notest script input { load_cst ($loaddata "data/1k.in") }
-- notest script input { load_cst ($loaddata "data/10k.in") }
-- notest script input { load_cst ($loaddata "data/100k.in") }
-- notest script input { load_cst ($loaddata "data/1mil.in") }
-- notest script input { load_cst ($loaddata "data/5mil.in") }

-- Benchmark AST generation1
-- ==
-- entry: generate_ast1
-- notest script input { load_cst1 ($loaddata "data/10_first.in") }
-- notest script input { load_cst1 ($loaddata "data/100_first.in") }
-- notest script input { load_cst1 ($loaddata "data/1k_first.in") }
-- notest script input { load_cst1 ($loaddata "data/10k_first.in") }
-- notest script input { load_cst1 ($loaddata "data/100k_first.in") }
-- notest script input { load_cst1 ($loaddata "data/1mil_first.in") }
-- notest script input { load_cst1 ($loaddata "data/5mil_first.in") }

entry load_ast expression =
    let cst_raw = parse_expression expression in 
    let cst = parse_raw_cst cst_raw in
    let ast = generate_ast expression cst in
    let ast' = map (\(p, n_opt) -> (p, from_opt (#num f64.lowest) n_opt)) ast
    in make_tree_root_minus_two2 ast'

entry load_ast1 expression =
    let cst_raw = parse_expression1 expression in 
    let cst = parse_raw_cst1 cst_raw in
    let ast = generate_ast1 expression cst in
    let ast' = map (\(p, n_opt) -> (p, from_opt (#num i32.lowest) n_opt)) ast
    in make_tree_root_minus_two ast'

-- Benchmark Tree Contraction
-- ==
-- entry: evaluate_tree
-- notest script input { load_ast ($loaddata "data/10.in") }
-- notest script input { load_ast ($loaddata "data/100.in") }
-- notest script input { load_ast ($loaddata "data/1k.in") }
-- notest script input { load_ast ($loaddata "data/10k.in") }
-- notest script input { load_ast ($loaddata "data/100k.in") }
-- notest script input { load_ast ($loaddata "data/1mil.in") }
-- notest script input { load_ast ($loaddata "data/5mil.in") }

-- Benchmark Tree Contraction1
-- ==
-- entry: evaluate_tree1
-- notest script input { load_ast1 ($loaddata "data/10_first.in") }
-- notest script input { load_ast1 ($loaddata "data/100_first.in") }
-- notest script input { load_ast1 ($loaddata "data/1k_first.in") }
-- notest script input { load_ast1 ($loaddata "data/10k_first.in") }
-- notest script input { load_ast1 ($loaddata "data/100k_first.in") }
-- notest script input { load_ast1 ($loaddata "data/1mil_first.in") }
-- notest script input { load_ast1 ($loaddata "data/5mil_first.in") }


-- Find lengths
-- ==
-- entry: find_lengths
-- script input {  ($loaddata "data/10.in") }
-- output { 0i64 0i64 }
-- script input {  ($loaddata "data/100.in") }
-- output { 0i64 0i64 }
-- script input {  ($loaddata "data/1k.in") }
-- output { 0i64 0i64 }
-- script input {  ($loaddata "data/10k.in") }
-- output { 0i64 0i64 }
-- script input {  ($loaddata "data/100k.in") }
-- output { 0i64 0i64 }
-- script input {  ($loaddata "data/1mil.in") }
-- output { 0i64 0i64 }
-- script input {  ($loaddata "data/5mil.in") }
-- output { 0i64 0i64 }
entry find_lengths expression =
    let cst_raw = parse_expression expression in
    let cst_raw_len = length cst_raw in
    let cst = parse_raw_cst cst_raw in
    let cst_len = length cst in
    (cst_raw_len, cst_len)

-- size| cst_raw_len | cst_len
-- 10  | 54 | 9
-- 100 | 522 | 85
-- 1k  | 5.137 | 859
-- 10k | 51.725 | 8.607
-- 100k | 519.379 | 86.531
-- 1mil | 5.187.187 | 864.611
-- 5mil | 