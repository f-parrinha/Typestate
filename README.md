# Stateful Mixed-Choice Typestates

This project aims to faithfully translate the definitions in my master thesis into OCaml, to verify their correctness.

Using the OCaml compiler helps surface type or logic errors in the translated definitions, guiding fixes before broader evaluation. Currently, the project evaluates concrete cases through a test suite using examples from the thesis as well as synthetic examples.

As future work, I plan to use [Cameleer](https://mariojppereira.github.io/cameleer.html) to formally prove the correctness of these definitions.

## Building and Running Tests
The project was created with `dune`. To build the project and run the test suite, execute:

```bash
dune build
dune test --force
```

The tests should yield OK in every case.

## Files
### types.ml
Contains the types expressed in the thesis, including production rules.

### definitions.ml
Contains the many definitions presented in the thesis.

## Tests
The actual tests are inside `test/tests` (e.g., `test/tests/test_actions.ml`).

### test_utils.ml
Contains helper functions used by the different tests.

### test_examples.ml
Contains test cases based on both examples from the thesis and synthetic examples (such as duplicate states and a non-productive cycle) to check the behaviour of the definitions:

- **Alternating Bit Protocol — Sender role** (Section 3.1, Fig. 3.3): used when testing `actions_t` (Definition 4.1.3, Section 4.1.2) and `def_t` (Definition 4.1.1, Section 4.1.2).
- **Bit Vote Protocol — Leader role** (Section 3.2, Fig. 3.7): used when testing `actions_t` (Definition 4.1.3, Section 4.1.2), `attrs_t` and its projections (Definition 4.1.5, Section 4.1.2), and `def_t` (Definition 4.1.1, Section 4.1.2).
- **Authentication Protocol** (Section 4.1.1, Fig. 4.1): used when testing `decisions_t` (Definition 4.1.7, Section 4.1.2).
- **Figure 4.3 graph** (Section 4.1.2, Fig. 4.3): used when testing `isReach` (Definition 4.1.12, Section 4.1.2) and `isProd` (Definition 4.1.13, Section 4.1.2).
