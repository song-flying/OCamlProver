(lang dune 3.19)

(name prover)

(generate_opam_files true)

(authors "Xiang Song <xsong1985@outlook.com>")

(maintainers "Xiang Song <xsong1985@outlook.com>")

(license UNLICENSED)

(package
 (name prover)
 (synopsis "A small tactical theorem prover learning project")
 (description
  "An OCaml learning project that implements a small tactical theorem prover using propositional syntax, sequents, proof states, tactics, and tacticals.")
 (depends ocaml)
 (tags
  (ocaml theorem-proving sequent-calculus tactics)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
