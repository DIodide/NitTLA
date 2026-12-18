(lang dune 3.17)
(name Nit)

(generate_opam_files true)

(package
 (name Nit)
 (depends ocaml dune core core_unix digestif yojson ppx_jane))
