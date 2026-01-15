clean:
	rm -rf data
	rm -f benchmark.c benchmark

dataset: clean
	mkdir data
	cd ../qc-expression-tests && cabal run generate-dataset expr2 10 && mv expr2_dataset.txt ../benchmark/data/10.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr2 100 && mv expr2_dataset.txt ../benchmark/data/100.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr2 1000 && mv expr2_dataset.txt ../benchmark/data/1k.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr2 10000 && mv expr2_dataset.txt ../benchmark/data/10k.in
	cd ../qc-expression-tests && cabal run generate-dataset expr2 100000 && mv expr2_dataset.txt ../benchmark/data/100k.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr2 1000000 && mv expr2_dataset.txt ../benchmark/data/1mil.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr2 5000000 && mv expr2_dataset.txt ../benchmark/data/5mil.in 
# 	Now onto the datasets for the simple things
	cd ../qc-expression-tests && cabal run generate-dataset expr 10 && mv expr_dataset.txt ../benchmark/data/10_first.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr 100 && mv expr_dataset.txt ../benchmark/data/100_first.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr 1000 && mv expr_dataset.txt ../benchmark/data/1k_first.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr 10000 && mv expr_dataset.txt ../benchmark/data/10k_first.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr 100000 && mv expr_dataset.txt ../benchmark/data/100k_first.in
	cd ../qc-expression-tests && cabal run generate-dataset expr 1000000 && mv expr_dataset.txt ../benchmark/data/1mil_first.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr 5000000 && mv expr_dataset.txt ../benchmark/data/5mil_first.in 

build:
	futhark c benchmark.fut

parse_expression:
	futhark bench --backend=c -e parse_expression benchmark.fut 

parse_raw_cst:
	futhark bench --backend=c -e parse_raw_cst benchmark.fut 

generate_ast:
	futhark bench --backend=c -e generate_ast benchmark.fut 

evaluate_tree:
	futhark bench --backend=c -e evaluate_tree benchmark.fut 

bench:
	futhark bench --backend=c benchmark.fut