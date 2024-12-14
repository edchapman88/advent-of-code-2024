(lang dune 3.16)

(name aoc)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Ed Chapman")

(maintainers "Ed Chapman")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name aoc)
 (synopsis "Advent of Code 2024")
 (description "A longer description")
 (depends ocaml unix dune core re containers-data)
 (tags
  (topics "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
