# Changelog

## Unreleased

- Modern toolchain: dune lang 3.25 / OCaml 5.x, ocamlformat 0.30 (`dune build @fmt`), dune-managed merlin
- Full ocamldoc documentation and a README
- New combinators: `Discrete.map2`, `Discrete.merge`, `Discrete.filter`, `Discrete.switch`, `Continuous.merge`, `Continuous.filter`, `Continuous.switch`, `Continuous.constant`, and non-raising `observe_opt`
- Batch driver entry points `refine_all` / `observe_all`
- Derived events store only their latest value and re-derive past values on demand (memoized per `observe`): bounded memory, no recomputation within a query
- opam packaging (`bttfrp.opam`) and CI (build/test/fmt/doc on OCaml 5.2-5.5)
