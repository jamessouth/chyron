(lang dune 3.20)

;dune pinned to 3.20.2

(name chyron)

(generate_opam_files true)

(source
 (github jamessouth/chyron))

(authors "James D. South")

(maintainers "James D. South")

(license MIT)

(documentation https://github.com/jamessouth/chyron/blob/master/README.md)

; (map_workspace_root false)

(package
 (name chyron)
 (synopsis "A text scroller/split-flap/chyron")
 (description "A text scroller/split-flap/chyron")
 (depends
  ocaml
  dune
  core
  ppx_jane
  core_unix
  (ppx_inline_test :with-test)
  ppx_deriving
  ppx_assert
  (qcheck-core :with-test)
  uuseg)
 (tags ("scroll split-flap chyron")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
; (depends ocaml dune base core ppx_jane core_unix ocaml-lsp-server ocamlformat odoc ppx_inline_test utop ppx_deriving ppx_assert qcheck-core)
