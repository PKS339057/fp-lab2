CABAL ?= cabal
GHC ?= ghc
HLINT ?= hlint
FOURMOLU ?= fourmolu
CABAL_OPTIONS ?=
CABAL_FLAGS = --with-compiler="$(GHC)" $(CABAL_OPTIONS)

.PHONY: build test lint format format-check check repl

build:
	$(CABAL) build $(CABAL_FLAGS) lib:fp-lab2

test: build
	$(CABAL) test $(CABAL_FLAGS) --test-show-details=direct test:fp-lab2-test

lint:
	$(HLINT) src test

format:
	$(FOURMOLU) --mode inplace src test

format-check:
	$(FOURMOLU) --mode check src test
	awk '/^```haskell$$/ { if (blocks++) print ""; code = 1; next } /^```$$/ { code = 0 } code' README.md | $(FOURMOLU) --mode check --ghc-opt=-XGHC2024 --stdin-input-file README.hs

check: format-check lint test

repl:
	$(CABAL) repl $(CABAL_FLAGS) lib:fp-lab2
