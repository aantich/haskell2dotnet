#!/bin/bash
set -e

# Build script for IL backend
# Prerequisites:
#   brew install mono    (provides ilasm — not in modern .NET SDK)
#   dotnet SDK           (already installed)

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_DIR="$(dirname "$SCRIPT_DIR")"

echo "=== Building RTS as library ==="
dotnet build "$PROJECT_DIR/rts/rts/rts/rts.csproj" -c Release -o "$SCRIPT_DIR/lib/"

echo "=== Assembling IL ==="
ilasm /dll /output="$SCRIPT_DIR/Generated.dll" "$SCRIPT_DIR/Generated.il"

# Copy rts.dll next to Generated.dll for assembly resolution
cp "$SCRIPT_DIR/lib/rts.dll" "$SCRIPT_DIR/"

echo "=== Creating runtimeconfig.json ==="
cat > "$SCRIPT_DIR/Generated.runtimeconfig.json" << 'EOF'
{
  "runtimeOptions": {
    "tfm": "net10.0",
    "framework": {
      "name": "Microsoft.NETCore.App",
      "version": "10.0.0"
    }
  }
}
EOF

echo "=== Running ==="
dotnet exec --runtimeconfig "$SCRIPT_DIR/Generated.runtimeconfig.json" "$SCRIPT_DIR/Generated.dll"
