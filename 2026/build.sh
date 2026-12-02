set -euxo pipefail
ghc -O3 -outputdir build -o build/main "$1/main.hs"
./build/main

