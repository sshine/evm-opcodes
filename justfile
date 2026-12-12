config := "--enable-tests --enable-benchmarks"

# List available recipes.
default:
    @just --list

# Format the whole tree (nixfmt, mdformat, fourmolu).
fmt:
    treefmt

# Check formatting without modifying files (CI).
fmt-check:
    treefmt --fail-on-change --no-cache

# hpack sync + version consistency (and tag match under GITHUB_REF).
sync:
    bash scripts/check-sync.sh

# Lint.
lint:
    hlint haskell/evm-opcodes/src/

# Build.
build:
    cabal build all {{ config }}

# Test.
test:
    cabal test all {{ config }} --test-show-details=always

# Run the benchmarks.
bench:
    cabal bench all {{ config }}

# Build documentation.
doc:
    cabal haddock all {{ config }}

# Everything CI runs.
ci: sync fmt-check lint test build doc
