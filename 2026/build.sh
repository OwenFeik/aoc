set -euo pipefail
ghc -O3 -outputdir build -o build/main "$1/main.hs"
start="${EPOCHREALTIME/./}"
./build/main
end="${EPOCHREALTIME/./}"
echo "Elapsed: $((end - start)) us"

