#!/bin/bash

# Sprawdzenie czy podano argument
if [ $# -ne 1 ]; then
    echo "Usage: $0 path/to/file.lat"
    exit 1
fi

# Pobranie ścieżki do pliku bez rozszerzenia
input_file="$1"
base_name="${input_file%.lat}"
llvm_file="${base_name}.ll"
bc_file="${base_name}.bc"
runtime_file="bin/runtime.bc"

# Sprawdzenie czy podany plik istnieje
if [ ! -f "$input_file" ]; then
    echo "File $input_file does not exist."
    exit 1
fi

# Krok 1: Generowanie kodu LLVM z pliku .lat
bin/main "$input_file" >"$llvm_file"
if [ $? -ne 0 ]; then
    echo "Error in generating LLVM code."
    exit 1
fi

# Krok 2: Konwersja kodu LLVM na bitkod LLVM
llvm-as "$llvm_file" -o "$bc_file"
if [ $? -ne 0 ]; then
    echo "Error in assembling LLVM code."
    exit 1
fi

# Krok 3: Linkowanie bitkodu z biblioteką runtime
llvm-link -o "$bc_file" "$bc_file" "$runtime_file"
if [ $? -ne 0 ]; then
    echo "Error in linking bitcode."
    exit 1
fi