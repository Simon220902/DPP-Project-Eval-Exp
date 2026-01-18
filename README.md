# DPP-Project-Eval-Exp
The arithmetic-parser/ directory contains our implementation of parallel expression evaluation. To test it out, load the `parallel_tree_contraction.fut` file in a Futhark repl and run `parse_and_evaluate2 "1+2*3"` on an input expression. The expression can contain decimal numbers matching the regex found in `arithmetic-parser/arithmetic2.alp`. as well as +, -, * and / operators. Note that there are some issues with prefix-minus and minus as an operator. Stick to using infix-minus and leave a space on either side.

The benchmark/ folder contains our benchmarks. The qc-expression-tests/ folder contains our QuickCheck tests.

## Testing
To run our QuickCheck tests, run `make test_c` from the root of the project.

## Benchmarking
To run our benchmarks, first run `make dataset` in the benchmark/ folder. Then run `make bench` ro run all benchmarks or you can benchmark a single pass of our pipeline by e.g. `make parse_raw_cst`. Note that most benchmarks by default use the C backend.