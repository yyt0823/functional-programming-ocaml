# COMP 302 — Programming Languages and Paradigms

Assignments and project for COMP 302 (Programming Languages and Paradigms) at McGill University. All code is written in OCaml, covering functional programming concepts from basic recursion to lazy evaluation and parser combinators.

---

## Repository Structure

```
.
├── hw1.ml                  # Basic OCaml & recursion
├── hw2.ml                  # Algebraic data types & tail recursion
├── hw3.ml                  # Church numerals & higher-order functions
├── hw4.ml                  # Trees & continuation-passing style (CPS)
├── hw5.ml                  # SAT solver with backtracking
├── hw6.ml                  # Mutable state & references
├── hw7.ml                  # Lazy streams & coinduction
├── COMP302 Assignment 8    # Written proofs (induction on lists & trees)
├── hw9.ml                  # CPS + streams (partition, Sieve of Eratosthenes)
└── project1.ml             # Parser combinator for a mini language
```

---

## Assignment Descriptions

### `hw1.ml` — Basic OCaml
Introduces OCaml fundamentals with simple recursive functions:
- **Manhattan distance** between two 2D points
- **Binomial coefficient** computation
- Basic list operations and pattern matching

### `hw2.ml` — Algebraic Data Types & Tail Recursion
Works with a custom `nat` type (`Z | S of nat`) representing Peano naturals:
- `nat_of_int` and `int_of_nat` conversion using tail-recursive helpers with accumulators
- Arithmetic operations on `nat` values

### `hw3.ml` — Church Numerals & Higher-Order Functions
Explores the lambda calculus encoding of natural numbers:
- Church numeral type `'b church = ('b -> 'b) -> 'b -> 'b`
- `to_int`, addition, multiplication, exponentiation, and predecessor in Church encoding
- Demonstrates that data can be represented purely as functions

### `hw4.ml` — Binary Trees & CPS
Introduces continuation-passing style (CPS) as a way to make recursive functions tail-recursive:
- `tree_depth_cps` — compute tree depth in CPS
- `tree_insert_cps` — BST insertion in CPS
- CPS transformations allow stack-safe traversal of arbitrary-depth trees

### `hw5.ml` — SAT Solver
Implements a backtracking SAT solver for Boolean formulas:
- `formula` type with variables, negation, conjunction, disjunction
- `find_sat_assignment` — search for a satisfying truth assignment using depth-first backtracking
- Uses `Variable_map` to track partial assignments

### `hw6.ml` — Mutable State & References
Simulates a stateful bank account using OCaml's `ref` cells:
- `open_account` returns a `bank_account` record with `deposit`, `withdraw`, `get_balance`
- Password protection with lockout after 3 failed attempts
- Raises exceptions for negative amounts, wrong passwords, and locked accounts

### `hw7.ml` — Lazy Streams & Coinduction
Defines infinite data structures using suspended computations (`Susp`):
- `repeat` — infinite stream of a single value
- `filter` — lazily filters elements of a stream
- **Lucas numbers** as a mutually recursive lazy stream
- Demonstrates coinductive reasoning over potentially infinite values

### `Assignment 8` — Equational Proofs
Written proofs using structural induction and equational reasoning:
- **Lemma 1.1**: `map` distributes over `@` (list append)
- **Lemma 1.2 / Theorem 1**: `map_rev_tr` (tail-recursive map+reverse) is equivalent to `map f (rev l)`
- **Theorem 2**: `tree_sum` and `tree_sum'` (accumulator version) are equivalent
- **Lemma 3 / Theorem 3**: `traverse` and `traverse'` (tail-recursive inorder traversal) are equivalent

### `hw9.ml` — CPS & Streams
Combines CPS with lazy streams:
- `partition_cps` — split a list into two sublists of equal sum using CPS for backtracking
- **Sieve of Eratosthenes** as a lazy stream producing all prime numbers

### `project1.ml` — Parser Combinator
Implements a parser combinator library for a small expression language:
- Parses integers, booleans, variables, binary operators (`+`, `-`, `*`, `<`, `=`), `let`, `if/then/else`, `fn`, `rec`
- Uses a monadic combinator style with `Parser.t` and operators like `>>=`, `<|>`, `<$>`
- Produces an `exp` AST used by the rest of the interpreter project

---

## Running the Code

Requires [OCaml](https://ocaml.org/) and [OPAM](https://opam.ocaml.org/).

```bash
# Run a single file interactively
ocaml hw1.ml

# Or use utop
utop
# then: #use "hw1.ml";;
```
