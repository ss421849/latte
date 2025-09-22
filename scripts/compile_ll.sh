#!/bin/bash

# Sprawdź czy podano argument
if [ "$#" -ne 1 ]; then
    echo "Użycie: $0 <ścieżka_do_pliku.ll>"
    exit 1
fi

# Pobierz ścieżkę do pliku
file_path="$1"

# Sprawdź, czy podana ścieżka jest plikiem .ll
if [[ "$file_path" != *.ll ]]; then
    echo "Podana ścieżka nie jest plikiem .ll"
    exit 1
fi

# Pobierz katalog i nazwę pliku bez rozszerzenia
directory=$(dirname "$file_path")
filename=$(basename -- "$file_path")
basename="${filename%.*}"
bc_file="$directory/$basename.bc"

# Uruchom llvm-as dla pliku .ll
llvm-as "$file_path" -o "$bc_file"
if [ $? -ne 0 ]; then
    echo "Błąd podczas uruchamiania llvm-as dla pliku $file_path"
    exit 1
fi

# Uruchom llvm-link dla pliku .bc i runtime.bc
llvm-link -o "$bc_file" "$bc_file" ./bin/runtime.bc
if [ $? -ne 0 ]; then
    echo "Błąd podczas uruchamiania llvm-link dla pliku $bc_file i ./bin/runtime.bc"
    exit 1
fi

# Uruchom lli dla pliku .bc
lli "$bc_file"
if [ $? -ne 0 ]; then
    echo "Błąd podczas uruchamiania lli dla pliku $bc_file"
    exit 1
fi