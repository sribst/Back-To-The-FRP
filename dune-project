(lang dune 3.25)

(name bttfrp)

(package
 (name bttfrp)
 (synopsis "Functional reactive programming over a discrete logical time")
 (description
  "Back-To-The-FRP is a small FRP library in OCaml: discrete and continuous \
   events over a logical integer time, with map/map2/merge/filter/switch, \
   complete/previous/fix combinators, and pull-based observation.")
 (maintainers "sribst")
 (authors "sribst")
 (license "GPL-3.0-or-later")
 (homepage "https://github.com/sribst/Back-To-The-FRP")
 (bug_reports "https://github.com/sribst/Back-To-The-FRP/issues")
 (depends
  (ocaml (>= 5.0))
  (dune :build)
  (alcotest :with-test)))
