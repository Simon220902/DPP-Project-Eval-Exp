import "../arithmetic-parser/lib/github.com/diku-dk/containers/opt"
import "../arithmetic-parser/arithmetic_program"
import "../arithmetic-parser/parallel_tree_contraction"
module Arithmetic2 = {
  import "../arithmetic-parser/arithmetic2"
  let parse = parse
  type node = parser.node u8 u8
}

entry parse_expression s = 
    match Arithmetic2.parse s :> opt ([](i64, Arithmetic2.node))
    case #some a -> a
    case #none -> assert false []

entry parse_raw_cst = makeAST2
entry generate_ast = makeActualAST2
entry evaluate_tree = expression_contraction2 false

-- Benchmark the alpacc parser
-- ==
-- entry: parse_expression
-- compiled input @ data/10.in
-- compiled input @ data/100.in
-- compiled input @ data/1k.in
-- compiled input @ data/10k.in
-- compiled input @ data/100k.in
-- compiled input @ data/1mil.in
-- compiled input @ data/5mil.in

entry load_raw_cst = parse_expression

-- Benchmark CST simplification
-- ==
-- entry: parse_raw_cst
-- script input { load_raw_cst ($loaddata "data/10.in") }
-- script input { load_raw_cst ($loaddata "data/100.in") }
-- script input { load_raw_cst ($loaddata "data/1k.in") }
-- script input { load_raw_cst ($loaddata "data/10k.in") }
-- script input { load_raw_cst ($loaddata "data/100k.in") }
-- script input { load_raw_cst ($loaddata "data/1mil.in") }
-- script input { load_raw_cst ($loaddata "data/5mil.in") }

entry load_cst expression =
    let cst_raw = parse_expression expression in 
    let cst = parse_raw_cst cst_raw in 
    (expression, cst)

-- Benchmark AST generation
-- ==
-- entry: generate_ast
-- script input { load_cst ($loaddata "data/10.in") }
-- script input { load_cst ($loaddata "data/100.in") }
-- script input { load_cst ($loaddata "data/1k.in") }
-- script input { load_cst ($loaddata "data/10k.in") }
-- script input { load_cst ($loaddata "data/100k.in") }
-- script input { load_cst ($loaddata "data/1mil.in") }
-- script input { load_cst ($loaddata "data/5mil.in") }

entry load_ast expression =
    let cst_raw = parse_expression expression in 
    let cst = parse_raw_cst cst_raw in
    let ast = generate_ast expression cst in
    let ast' = map (\(p, n_opt) -> (p, from_opt (#num f64.lowest) n_opt)) ast
    in make_tree_root_minus_two2 ast'

-- Benchmark Tree Contraction
-- ==
-- entry: evaluate_tree
-- script input { load_ast ($loaddata "data/10.in") }
-- script input { load_ast ($loaddata "data/100.in") }
-- script input { load_ast ($loaddata "data/1k.in") }
-- script input { load_ast ($loaddata "data/10k.in") }
-- script input { load_ast ($loaddata "data/100k.in") }
-- script input { load_ast ($loaddata "data/1mil.in") }
-- script input { load_ast ($loaddata "data/5mil.in") }