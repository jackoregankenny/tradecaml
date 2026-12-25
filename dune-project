(lang dune 3.15)
(name tradecaml)

(generate_opam_files true)

(license MIT)
(authors "Jack O'Regan Kenny")
(maintainers "https://github.com/jackoregankenny/tradecaml/issues")
(source (github jackoregankenny/tradecaml))

(package
 (name tradecaml)
 (synopsis "Headless trading primitives for OxCaml")
 (description
  "A kit for trading terminals and tools. Use the matching engine, market data
   structures, time series, indicators, chart geometry, tables and keymaps
   independently or through the Tradecaml umbrella library.")
 (depends
  (ocaml-variants (= 5.2.0+ox))
  (oxcaml-compiler (>= 5.2.0minus39))
  (dune (>= 3.24.2))
  (qcheck-core (and :with-test (>= 0.91)))))

(package
 (name tradecaml-web)
 (synopsis "Browser widgets and JavaScript bundle for tradecaml")
 (description
  "Canvas and WebGPU rendering, pointer input, charts and sparklines for
   trading terminals in the browser. Includes a JavaScript API built with
   js_of_ocaml.")
 (depends
  (tradecaml (= :version))
  (dune (>= 3.24.2))
  (js_of_ocaml-compiler (= 6.3.2+ox))))

(package
 (name tradecaml-bonsai)
 (synopsis "Bonsai chart component for tradecaml")
 (description
  "A Bonsai component that connects tradecaml-web charts to reactive market
   data, indicators, drawings and interaction callbacks.")
 (depends
  (tradecaml (= :version))
  (tradecaml-web (= :version))
  (dune (>= 3.24.2))
  (core (= v0.18~preview.130.106+341))
  (bonsai (= v0.18~preview.130.106+341))
  (bonsai_web (= v0.18~preview.130.106+341))
  (ppx_jane (= v0.18~preview.130.106+341))
  (js_of_ocaml (= 6.3.2+ox))
  (js_of_ocaml-ppx (= 6.3.2+ox))))
