# Latte Compiler

This is a student project implementing a compiler for the **Latte language**, a simple language with C-like syntax.  
The exact specification of the Latte language can be found [here](https://www.mimuw.edu.pl/~ben/Zajecia/Mrj2024/latte-en.html).

## Technologies Used

- **Haskell** (GHC ≥ 9.2.8)
- **BNFC** for grammar parsing (syntax defined in `syntax.cf`)
- **LLVM** (≥ 7.0.1)

## Project Structure

The project is divided into three main modules:

### Frontend

- Parsing Latte source code
- Semantic validation
- Generating intermediate code (Quadruple)

### Backend

- Generating LLVM code from intermediate (Quadruple) representation

### Optimizations

- **LCSE** (Local Common Subexpression Elimination)
- **Dead code elimination**

## Building and Running

To build the project, simply run:

```bash
make
```

This will create the `bin` and `build` directories and the executable `latc_llvm`.

To compile a Latte source file:

```bash
./latc_llvm path/to/file.input
```

where `path/to/file.input` is the path to your Latte source file.  
The compiler will generate `.ll` and `.bc` files in the same directory as your input file.

To run the generated LLVM bytecode:

```bash
lli path/to/file.bc
```

## Testing

The project includes a suite of tests in the `lattests` directory.

- **lattests/bad** contains erroneous Latte programs. The compiler should report errors for these.
- **lattests/good** contains valid Latte programs.
- The expected output for each program is in the corresponding `.output` file.

To run the tests, use the provided script:

```bash
./test.sh lattests/good
./test.sh lattests/bad
```

## Requirements

- [Haskell](https://www.haskell.org/) (GHC version ≥ 9.2.8)
- [LLVM](https://llvm.org/) (version ≥ 7.0.1)

## License

This project is intended for educational purposes.
