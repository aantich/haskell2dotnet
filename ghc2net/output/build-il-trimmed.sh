#!/bin/bash
set -e

# Build script for IL backend with .NET IL trimming
# Produces a trimmed, self-contained executable
#
# Prerequisites:
#   brew install mono    (provides ilasm)
#   dotnet SDK 8+        (provides ILLink trimmer)

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_DIR="$(dirname "$SCRIPT_DIR")"
TRIM_DIR="$SCRIPT_DIR/trimmed"

echo "=== Building RTS as library ==="
dotnet build "$PROJECT_DIR/rts/rts/rts/rts.csproj" -c Release -o "$SCRIPT_DIR/lib/"

echo "=== Assembling IL ==="
ilasm /dll /output="$SCRIPT_DIR/Generated.dll" "$SCRIPT_DIR/Generated.il"

# Copy rts.dll next to Generated.dll for assembly resolution
cp "$SCRIPT_DIR/lib/rts.dll" "$SCRIPT_DIR/"

echo "=== Before trimming ==="
du -sh "$SCRIPT_DIR/Generated.dll" "$SCRIPT_DIR/rts.dll"

# Create a temporary publish project that wraps Generated.dll
TMPPROJ="$SCRIPT_DIR/.trim-project"
rm -rf "$TMPPROJ"
mkdir -p "$TMPPROJ"

cat > "$TMPPROJ/TrimWrapper.csproj" << 'CSPROJ'
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net10.0</TargetFramework>
    <ImplicitUsings>disable</ImplicitUsings>
    <Nullable>disable</Nullable>
    <!-- Trimming config -->
    <PublishTrimmed>true</PublishTrimmed>
    <TrimMode>link</TrimMode>
    <SuppressTrimAnalysisWarnings>true</SuppressTrimAnalysisWarnings>
    <!-- Suppress ILLink warnings for reflection-heavy RTS code -->
    <TrimmerSingleWarn>false</TrimmerSingleWarn>
  </PropertyGroup>
  <ItemGroup>
    <!-- Reference Generated.dll as the main assembly -->
    <Reference Include="Generated">
      <HintPath>../Generated.dll</HintPath>
    </Reference>
    <Reference Include="rts">
      <HintPath>../rts.dll</HintPath>
    </Reference>
  </ItemGroup>
</Project>
CSPROJ

# Minimal Program.cs that calls Generated.dll's Main
cat > "$TMPPROJ/Program.cs" << 'CS'
class Program {
    static void Main(string[] args) {
        HsGenerated.Module.Main(args);
    }
}
CS

echo "=== Publishing with IL trimming ==="
rm -rf "$TRIM_DIR"
dotnet publish "$TMPPROJ/TrimWrapper.csproj" \
    -c Release \
    -o "$TRIM_DIR" \
    --self-contained false \
    -v quiet 2>&1 | grep -v "warning IL" || true

echo ""
echo "=== After trimming ==="
du -sh "$TRIM_DIR"/*.dll 2>/dev/null | sort -rh
echo ""
echo "Total trimmed size:"
du -sh "$TRIM_DIR"

# Clean up temp project
rm -rf "$TMPPROJ"

echo ""
echo "=== Running trimmed build ==="
dotnet "$TRIM_DIR/TrimWrapper.dll"
