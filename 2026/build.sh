set -euxo pipefail
ghc -outputdir build -o build/main "$1/main.hs"
./build/main

