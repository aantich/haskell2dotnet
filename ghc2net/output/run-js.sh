#!/bin/bash
# Run the generated JS code with Node.js
# Copies RTS files alongside generated code, then runs

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
RTS_DIR="$SCRIPT_DIR/../rts-js"

# Copy RTS files alongside generated code
cp "$RTS_DIR"/stg.mjs "$SCRIPT_DIR/"
cp "$RTS_DIR"/primops.mjs "$SCRIPT_DIR/"
cp "$RTS_DIR"/package.json "$SCRIPT_DIR/package.json.bak" 2>/dev/null

# Copy interop files
cp "$RTS_DIR"/jsops.mjs "$SCRIPT_DIR/" 2>/dev/null
cp "$RTS_DIR"/marshal.mjs "$SCRIPT_DIR/" 2>/dev/null

# Ensure package.json with type:module exists
if [ ! -f "$SCRIPT_DIR/package.json" ] || ! grep -q '"type": "module"' "$SCRIPT_DIR/package.json" 2>/dev/null; then
    echo '{ "type": "module" }' > "$SCRIPT_DIR/package-esm.json"
fi

# Run with Node.js
node "$SCRIPT_DIR/generated.mjs"
