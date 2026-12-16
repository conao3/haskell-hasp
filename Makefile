.PHONY: all build test
all: build

build:
	cabal build

test:
	cabal test
