#!/bin/bash
# Pre-compile generated Haskell bindings to .hi/.o files.
# Usage: ./tools/precompile-bindings.sh [bindings-dir]
#
# DotNet.hs must be compiled first (it's the dependency for all bindings).
# When .hi files exist alongside .hs, GHC uses pre-compiled interfaces.

set -e

BINDINGS_DIR="${1:-bindings}"

if [ ! -d "$BINDINGS_DIR" ]; then
    echo "Error: bindings directory '$BINDINGS_DIR' not found"
    exit 1
fi

echo "=== Pre-compiling bindings in $BINDINGS_DIR ==="

# Compile DotNet.hs first (dependency for all bindings)
echo "Compiling DotNet.hs..."
stack ghc -- -c -i. -i"$BINDINGS_DIR" -no-link DotNet.hs \
    -odir "$BINDINGS_DIR" -hidir "$BINDINGS_DIR" 2>&1

# Compile all generated binding modules
# Sort ensures parent modules compile before children
find "$BINDINGS_DIR" -name '*.hs' | sort | while read f; do
    echo "Compiling $f..."
    stack ghc -- -c -i. -i"$BINDINGS_DIR" -no-link "$f" \
        -odir "$BINDINGS_DIR" -hidir "$BINDINGS_DIR" 2>&1
done

echo "=== Pre-compilation complete ==="
echo "Generated .hi/.o files in $BINDINGS_DIR/"
find "$BINDINGS_DIR" -name '*.hi' -o -name '*.o' | sort
