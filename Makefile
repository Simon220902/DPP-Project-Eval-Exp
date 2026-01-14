test:
	futhark c -o qc-expression-tests/parallel_tree_contraction ./arithmetic-parser/parallel_tree_contraction.fut
	cd qc-expression-tests && \
	cabal test