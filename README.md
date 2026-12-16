# Stateful Mixed-Choice Typestates

This project aims to faithfully translate the definitions in my master thesis into OCaml, to verify their correctness.

As of now, the idea is to provide a set of tests verify their correctness in those specific cases. The main goal is to check if _isReach_ and _isProd_ are correct.

As future work, I intend to use Cameleer to prove they are correct.


To verify that these definitions are correct, execute:
- dune build
- dune test

The tests should yield OK in every case.

## Files
### types.ml

Contains the types expressed in the thesis, including production rules

### definitions.ml

Contains the many definitions presented in the thesis.

### wellformedness.ml
Contains well-formedness rules. Ensuring they are properly translated is future work. 


## Tests
