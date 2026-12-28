# Functional MPC for autonomous racing: Parts I to IV

Implement the functions marked `undefined` in `src/MPC/`, following the specification.
Keep every type signature as given. `src/MPC/Types.hs` and the code marked "Given code" must not be changed.

| Module | Part | Marks |
| --- | --- | --- |
| `src/MPC/Linear.hs` | I. Linear algebra | 8 |
| `src/MPC/Track.hs` | II. Track geometry | 10 |
| `src/MPC/Model.hs` | III. Vehicle models | 8 |
| `src/MPC/Linearise.hs` | IV. Linearisation | 6 |

Allowed imports: `Prelude`, `Data.List`, `Data.Maybe`.

## Running

```
cabal build            # compile the library
cabal test             # run all tests; prints a summary per question
cabal repl             # GHCi with the library loaded
cabal repl tests       # GHCi with the tests loaded; type  main  to run them
```

In `cabal repl`, switch module with `:m *MPC.Model` (for example), and reload after editing with `:r`.

The tests are the examples from the spec plus a few extra cases per question. They compare doubles
with a relative tolerance of 1e-5, so the 6-significant-figure values in the spec are accepted.
An unimplemented function shows up as `exception: Prelude.undefined` for its own tests only.
Passing every test does not guarantee full marks: the tests are not exhaustive.
