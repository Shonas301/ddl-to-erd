SRC := app src test

.PHONY: build test accept fmt fmt-check lint check

build:
	cabal build all

test:
	cabal test --test-show-details=direct

# regenerate golden .mmd files from current output; review the diff after
accept:
	cabal test --test-options=--accept

fmt:
	fourmolu --mode inplace $(SRC)

fmt-check:
	fourmolu --mode check $(SRC)

lint:
	hlint $(SRC)

check: fmt-check lint test
