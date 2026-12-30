#!/bin/sh
# Builds the compiler with seed/ves, builds it again with the result, and stops unless both are equal.
# "build.sh seed" then keeps the new compiler as the seed.
set -e
cd "$(dirname "$0")"

mkdir -p build
seed/ves . > /dev/null
mv build/program build/ves
build/ves . > /dev/null
mv build/program build/ves.again
seed_differs=0
cmp -s build/ves build/ves.again || seed_differs=1
if [ $seed_differs = 1 ]; then
    build/ves.again . > /dev/null
    mv build/program build/ves
    cmp build/ves build/ves.again
fi
mv build/ves.again build/ves
echo "build/ves is ready, $(wc -c < build/ves) bytes"
if [ "$1" = seed ]; then
    cp build/ves seed/ves
    echo "seed/ves is replaced"
fi
