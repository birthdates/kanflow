.PHONY: build run test bench preview clean

build:
	cabal build

run:
	cabal run kanflow

demo:
	cabal run kanflow -- --demo

test:
	cabal test --test-show-details=direct

bench:
	cabal run kanflow -- bench

preview:
	cabal run kanflow -- preview

clean:
	cabal clean
