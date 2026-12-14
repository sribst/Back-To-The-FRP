# Back-To-The-FRP

A small **functional reactive programming (FRP)** library in OCaml, built
around a discrete logical time.

An *event* is a value that evolves over time. Time is a non-negative integer
(`Bttfrp.Time`), starting at `origin = 0`. There are two kinds of events:

- **discrete** events, which occur at isolated instants (`Discrete.create`,
  `Discrete.map`, `Discrete.map2`, `Discrete.merge`, `Discrete.filter`,
  `Discrete.switch`, `Discrete.previous`, `Discrete.fix`);
- **continuous** events, which hold a value over intervals of time
  (`Continuous.create`, `Continuous.map`, `Continuous.map2`,
  `Continuous.complete`, `Continuous.complete_default`,
  `Continuous.previous`, `Continuous.fix`, `Continuous.constant`,
  `Continuous.merge`, `Continuous.filter`, `Continuous.switch`).

Primitive events are fed with `Bttfrp.refine` and read with `Bttfrp.observe`
(or `Bttfrp.observe_opt` for a non-raising read). To replay a whole scenario at
once, use the batch driver entry points `Bttfrp.refine_all` (inputs given as
`(time, value)` pairs, applied in time order) and `Bttfrp.observe_all`;
derived events are built from them with the combinators above. Recursive
feedback loops (an editor whose text depends on its previous text) are
expressed with `Continuous.fix`.

## Example

```ocaml
let user = Bttfrp.Discrete.create () in
let user_c = Bttfrp.Continuous.complete_default ~default:0 user in
let doubled = Bttfrp.Continuous.map ~f:(fun x -> 2 * x) user_c in

Bttfrp.refine user (Bttfrp.Time.of_int 0) 21;
Bttfrp.observe ~produce:false doubled (Bttfrp.Time.of_int 0);;
(* => 42 *)
```

See [`example/editor.ml`](example/editor.ml) for a complete model of a text
editor (cursor moves, insert, delete) written with `fix` + `previous` + `map2`,
and [`example/bash_editor.ml`](example/bash_editor.ml) for an interactive
front-end.

## Build and test

The project uses [dune](https://dune.readthedocs.io) (lang 3.25) and targets
recent OCaml 5.x. With an opam switch set up:

```sh
opam install . --deps-only --with-test   # dune, alcotest, ocamlformat, merlin
dune build                               # compile library + example + tests
dune runtest                             # run the test suite
dune build @fmt                          # check formatting (ocamlformat)
dune fmt                                 # apply formatting
dune exec example/bash_editor.exe         # run the interactive editor demo
```

Editor integration (completion, type lookup, errors) works out of the box
with [merlin](https://github.com/ocaml/merlin): dune generates the `.merlin`
files on build (they are gitignored).

## Project layout

```
src/       the bttfrp library (event.ml implements the model; bttfrp.mli is the public API)
example/   the editor library and its interactive bash front-end
test/      alcotest suites: basic FRP semantics (test/basic.ml) and editor scenarios (test/test_editor.ml)
```

## Driving time

The library is purely logical-time and pull-based: it never spawns threads.
Advance time yourself — `Bttfrp.Driver.ticker ()` gives you a tick event plus a
`tick ()` function to call from your own event loop, Lwt timer, or test script
(`refine_all` replays a whole scripted scenario at once).

## Implementation notes

The library is pull-based: primitive events keep the history of their
occurrences (the only materialized storage), while derived events keep only
their latest value and re-derive past values on demand. Each `observe` call is
memoized, so every event is computed at most once per observation — bounded
memory, no recomputation within a query.

## Documentation

The public API is documented with ocamldoc comments; generate the HTML docs
with:

```sh
dune build @doc
```

## License

GPL-3.0 — see [LICENSE](LICENSE).
