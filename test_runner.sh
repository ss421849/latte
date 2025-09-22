#!/bin/bash

# Sprawdzenie, czy podano katalog z testami
if [ "$#" -ne 1 ]; then
    echo "Usage: $0 <test-directory>"
    exit 1
fi

TEST_DIR="$1"

# Sprawdzenie, czy katalog istnieje
if [ ! -d "$TEST_DIR" ]; then
    echo "Error: Directory $TEST_DIR does not exist."
    exit 1
fi

# Inicjalizacja liczników
total_tests=0
passed_tests=0

# Iteracja przez wszystkie pliki .lat w katalogu
for lat_file in "$TEST_DIR"/*.lat; do
    # Pomijanie, jeśli brak plików .lat
    [ -e "$lat_file" ] || continue

    total_tests=$((total_tests + 1))
    test_name=$(basename "$lat_file" .lat)
    output_file="$TEST_DIR/$test_name.output"

    # Uruchomienie kompilatora na pliku .lat
    ./latc_llvm "$lat_file" > tmp_stdout 2> tmp_stderr
    compile_exit_code=$?

    # Pobranie pierwszej linii stderr
    first_line_stderr=$(head -n 1 tmp_stderr)

    if [ -f "$output_file" ]; then
        # Oczekiwany przypadek akceptacji programu
        if [ "$compile_exit_code" -eq 0 ] && [ "$first_line_stderr" = "OK" ]; then
            echo "Test $test_name: PASSED (expected accepted program)"
            passed_tests=$((passed_tests + 1))
        else
            echo "Test $test_name: FAILED (expected accepted program)"
        fi
    else
        # Oczekiwany przypadek odrzucenia programu
        if [ "$compile_exit_code" -ne 0 ] && [ "$first_line_stderr" = "ERROR" ]; then
            echo "Test $test_name: PASSED (expected rejected program)"
            passed_tests=$((passed_tests + 1))
        else
            echo "Test $test_name: FAILED (expected rejected program)"
        fi
    fi
done

# Usunięcie tymczasowych plików
rm -f tmp_stdout tmp_stderr

# Wyświetlenie podsumowania
echo "Tests run: $total_tests"
echo "Tests passed: $passed_tests"
echo "Tests failed: $((total_tests - passed_tests))"
