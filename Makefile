ptc_bin:
	cd arithmetic-parser && futhark pkg sync && cd ..
	futhark c -o qc-expression-tests/parallel_tree_contraction ./arithmetic-parser/parallel_tree_contraction.fut

test:
	cd qc-expression-tests && \
	cabal test

test_c: ptc_bin test