#!/bin/bash

# Define colors
GREEN='\033[0;32m'
RED='\033[0;31m'
NC='\033[0m' # No Color

# Check if argument is provided
if [ "$#" -ne 1 ]; then
    echo "Usage: $0 <directory_path>"
    exit 1
fi

# Get the directory path
directory="$1"

# Check if the provided path is a directory
if [ ! -d "$directory" ]; then
    echo "The provided path is not a directory"
    exit 1
fi

# Initialize summary variables
total_tests=0
passed_tests=0

# Iterate over all .lat files in the directory
for lat_file in "$directory"/*.lat; do
    # Check if the file exists (in case there are no .lat files)
    if [ ! -f "$lat_file" ]; then
        echo "No .lat files found in directory $directory"
        exit 1
    fi

    # Increment test counter
    total_tests=$((total_tests + 1))

    # Run ./latc_llvm for the .lat file
    ./latc_llvm "$lat_file"
    if [ $? -ne 0 ]; then
        echo -e "${RED}Error while compiling file $lat_file${NC}"
        continue
    fi

    # Get the filename without extension
    filename=$(basename -- "$lat_file")
    basename="${filename%.*}"
    bc_file="$directory/$basename.bc"
    output_file="$directory/$basename.output"
    input_file="$directory/$basename.input"
    result_file="$directory/$basename.result"

    # Check if the .bc file was generated
    if [ ! -f "$bc_file" ]; then
        echo -e "${RED}File $bc_file not found${NC}"
        continue
    fi

    # Run the .bc file and save the output, redirecting input if the .input file exists
    if [ -f "$input_file" ]; then
        lli "$bc_file" < "$input_file" > "$result_file"
    else
        lli "$bc_file" > "$result_file"
    fi

    if [ $? -ne 0 ]; then
        echo -e "${RED}Error while running file $bc_file${NC}"
        continue
    fi

    # Compare the result with the expected output
    if diff -q "$result_file" "$output_file" > /dev/null; then
        echo -e "${GREEN}Test $basename: SUCCESS${NC}"
        passed_tests=$((passed_tests + 1))
    else
        echo -e "${RED}Test $basename: FAILURE${NC}"
    fi
done

# Test summary
echo ""
echo "Test summary:"
echo "Total number of tests: $total_tests"
echo "Number of tests passed: $passed_tests"