clean:
	rm -rf data
	rm -f benchmark.c benchmark

dataset: clean
	mkdir data
	cd ../qc-expression-tests && cabal run generate-dataset expr2 10 && mv expr2_dataset.txt ../benchmark/data/10.in && mv expr2.txt ../benchmark/data/expr2_10.txt
	cd ../qc-expression-tests && cabal run generate-dataset expr2 100 && mv expr2_dataset.txt ../benchmark/data/100.in && mv expr2.txt ../benchmark/data/expr2_100.txt
	cd ../qc-expression-tests && cabal run generate-dataset expr2 1000 && mv expr2_dataset.txt ../benchmark/data/1k.in && mv expr2.txt ../benchmark/data/expr2_1k.txt
	cd ../qc-expression-tests && cabal run generate-dataset expr2 10000 && mv expr2_dataset.txt ../benchmark/data/10k.in && mv expr2.txt ../benchmark/data/expr2_10k.txt
	cd ../qc-expression-tests && cabal run generate-dataset expr2 100000 && mv expr2_dataset.txt ../benchmark/data/100k.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr2 1000000 && mv expr2_dataset.txt ../benchmark/data/1mil.in 
	cd ../qc-expression-tests && cabal run generate-dataset expr2 5000000 && mv expr2_dataset.txt ../benchmark/data/5mil.in 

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