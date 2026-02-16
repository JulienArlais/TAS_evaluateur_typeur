#!/bin/bash

set -e

make

echo "Lancement des tests :"

for file in Tests/*.txt; do
    echo "Test : $file"
    ./eval "$file"
done

echo "Fin de l'exécution des tests"
