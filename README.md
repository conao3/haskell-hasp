<p align="center"><img src="docs/assets/banner.png" alt="hasp: A small Lisp interpreter written in Haskell" width="880"></p>

<p align="center"><strong>A small Lisp interpreter written in Haskell</strong></p>

<p align="center"><a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/haskell-hasp" alt="License"></a> <a href="https://github.com/conao3/haskell-hasp/stargazers"><img src="https://img.shields.io/github/stars/conao3/haskell-hasp?style=flat" alt="GitHub stars"></a></p>

<p align="center"><a href="#getting-started">Getting Started</a> | <a href="#language-features">Language Features</a> | <a href="#license">License</a></p>

<h1>hasp</h1>

A minimal Lisp interpreter written in Haskell. The name combines "Haskell" and "Lisp" to reflect its dual heritage.

## Overview

hasp implements a small but functional subset of Lisp with support for:

- Integer literals and symbols
- Conditionals with `if`
- Variable bindings with `def`
- First-class functions with `lambda`
- Unevaluated data with `quote`

## Getting Started

### Prerequisites

- GHC 9.12 with `base` 4.21.3.0 or newer within the 4.21 series
- Cabal 3.0 or later

### Building

```sh
cabal build
```

### Running

```sh
cabal run hasp
```

The REPL reads one expression per line. Blank lines are ignored. A syntax or
evaluation error is reported on standard error without losing previous definitions.
Send EOF (usually Ctrl-D on Unix) to exit.

### Running a script

Pass `--batch` to read a script from standard input without prompts:

```sh
cabal run -v0 hasp -- --batch < script.lisp
```

For example, this script prints `1` and `2` on separate lines:

```lisp
(def a 1)
(if a
    2
    3)
```

Batch mode accepts forms across lines and more than one form per line. It prints
each result to standard output. On the first error, it reports the error to
standard error, exits with status 1, and does not evaluate the rest of the script.

### Testing

Run `cabal test` (or `make test`) to exercise both modes against the built
executable. The tests do not need network access.

## Language Features

### Atoms

Integers and symbols are the basic building blocks:

```lisp
> 1
1
> 42
42
```

### Conditionals

Only the integer `0` is false. `if` evaluates exactly one branch:

```lisp
> (if 1 2 3)
2
> (if 0 2 3)
3
```

### Variable Definitions

Use `def` to bind values to names:

```lisp
> (def a 1)
1
> a
1
```

### Lambda Functions

Create anonymous functions with `lambda`:

```lisp
> (lambda (a) (if a 2 3))
#<lambda:a>
> ((lambda (a) (if a 2 3)) 1)
2
> ((lambda (a) (if a 2 3)) 0)
3
```

Combine `def` and `lambda` to define named functions:

```lisp
> (def f (lambda (a) (if a 2 3)))
#<lambda:a>
> (f 1)
2
> (f 0)
3
```

Arguments are evaluated before the function body runs. Parameter bindings
are temporary and can shadow names from the caller. A function looks up free names
in the caller's environment; it does not capture the environment where it was
defined. A `def` executed as the function body, or as its selected `if` branch,
still updates the session.

### Quoting

Use `quote` to return a symbol or list without evaluating it:

```lisp
> (quote (hello 42))
(hello 42)
```

## License

Apache-2.0
