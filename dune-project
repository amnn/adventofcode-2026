(lang dune 3.24)

(name adventofcode)

(generate_opam_files true)

(authors "Ashok Menon")
(maintainers "Ashok Menon")

(package
 (name adventofcode)
 (synopsis "Solutions to Advent of Code 2026")
 (depends
  (ocaml (= 5.5.2))
  z3
  zarith))
