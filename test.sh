#!/bin/bash

# Definiowanie kolorów
GREEN='\033[0;32m'
RED='\033[0;31m'
NC='\033[0m' # No Color

# Sprawdź czy podano argument
if [ "$#" -ne 1 ]; then
    echo "Użycie: $0 <ścieżka_do_katalogu>"
    exit 1
fi

# Pobierz ścieżkę do katalogu
directory="$1"

# Sprawdź, czy podana ścieżka jest katalogiem
if [ ! -d "$directory" ]; then
    echo "Podana ścieżka nie jest katalogiem"
    exit 1
fi

# Inicjalizacja zmiennych do podsumowania
total_tests=0
passed_tests=0

# Przejdź przez wszystkie pliki .lat w katalogu
for lat_file in "$directory"/*.lat; do
    # Sprawdź, czy plik istnieje (w przypadku braku plików .lat)
    if [ ! -f "$lat_file" ]; then
        echo "Brak plików .lat w katalogu $directory"
        exit 1
    fi

    # Zwiększ licznik testów
    total_tests=$((total_tests + 1))

    # Uruchom ./latc_llvm dla pliku .lat
    ./latc_llvm "$lat_file"
    if [ $? -ne 0 ]; then
        echo -e "${RED}Błąd podczas kompilacji pliku $lat_file${NC}"
        continue
    fi

    # Pobierz nazwę pliku bez rozszerzenia
    filename=$(basename -- "$lat_file")
    basename="${filename%.*}"
    bc_file="$directory/$basename.bc"
    output_file="$directory/$basename.output"
    input_file="$directory/$basename.input"
    result_file="$directory/$basename.result"

    # Sprawdź, czy plik .bc został wygenerowany
    if [ ! -f "$bc_file" ]; then
        echo -e "${RED}Nie znaleziono pliku $bc_file${NC}"
        continue
    fi

    # Uruchom plik .bc i zapisz wynik, przekierowując wejście jeśli istnieje plik .input
    if [ -f "$input_file" ]; then
        lli "$bc_file" < "$input_file" > "$result_file"
    else
        lli "$bc_file" > "$result_file"
    fi

    if [ $? -ne 0 ]; then
        echo -e "${RED}Błąd podczas uruchamiania pliku $bc_file${NC}"
        continue
    fi

    # Porównaj wynik z oczekiwanym wyjściem
    if diff -q "$result_file" "$output_file" > /dev/null; then
        echo -e "${GREEN}Test $basename: SUKCES${NC}"
        passed_tests=$((passed_tests + 1))
    else
        echo -e "${RED}Test $basename: NIEPOWODZENIE${NC}"
    fi
done

# Podsumowanie testów
echo ""
echo "Podsumowanie testów:"
echo "Całkowita liczba testów: $total_tests"
echo "Liczba testów zakończonych powodzeniem: $passed_tests"