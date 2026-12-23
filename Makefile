# Raskell Makefile

.PHONY: all build test clean install repl bench fmt lint

GHC = ghc
GHC_OPTS = -O2 -isrc -Wall -Wcompat -Widentities -Wincomplete-record-updates -Wincomplete-uni-patterns -Wmissing-export-lists -Wmissing-home-modules -Wpartial-fields -Wredundant-constraints
CABAL = cabal
BUILD_DIR = dist-newstyle
EXE = raskell-bin

all: build

build: $(EXE)

$(EXE): src/Main/Main.hs
	$(GHC) $(GHC_OPTS) -o $@ $<

cabal-build:
	$(CABAL) build --enable-optimization

cabal-test:
	$(CABAL) test

test: cabal-test

repl: $(EXE)
	./$(EXE) --repl

run-example: $(EXE)
	./$(EXE) examples/test2.rhs

bench: $(EXE)
	./$(EXE) examples/bench.rhs

fmt:
	ormolu -m inplace src/**/*.hs

lint:
	hlint src

clean:
	rm -f $(EXE)
	rm -rf src/**/*.hi src/**/*.o
	rm -rf $(BUILD_DIR)

install: cabal-build
	$(CABAL) install --installdir=$(HOME)/.local/bin

dev: $(EXE)
	./$(EXE) --repl

ghcid:
	ghcid --command="cabal repl" --test=":main --repl"

# Cross-compilation targets
cross-arm64:
	$(GHC) $(GHC_OPTS) -target aarch64-linux-gnu -o $(EXE)-arm64 src/Main/Main.hs

cross-wasm:
	$(GHC) $(GHC_OPTS) -target wasm32-wasi -o $(EXE).wasm src/Main/Main.hs

# Development helpers
watch:
	ls src/**/*.hs | entr -c make build

ghci:
	$(GHC) $(GHC_OPTS) -interactive src/Main/Main.hs