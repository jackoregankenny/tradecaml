(lang dune 3.15)
(name tradecaml)

(generate_opam_files false)

(license MIT)
(source (github jackoregankenny/tradecaml))

(package
 (name tradecaml)
 (synopsis "Fast, beautiful time-series charts in OCaml")
 (depends
  (ocaml (>= 5.1))
  dune
  (js_of_ocaml-compiler :build)
  brr
  (alcotest :with-test)
  (qcheck-core :with-test)
  (qcheck-alcotest :with-test)))
