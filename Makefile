.PHONY: test

test:
	cabal run example -- "images/deborah.jpeg" deborah.png
