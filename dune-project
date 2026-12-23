(lang dune 3.18)
(name gendarme)
(version 0.7.0)
(generate_opam_files true)
(license MIT)
(authors "Benjamin Somers <benjamin.somers@imt-atlantique.fr>")
(maintainers "Benjamin Somers <benjamin.somers@imt-atlantique.fr>")
(homepage "https://github.com/bensmrs/gendarme")
(source (github "bensmrs/gendarme"))
(bug_reports "https://github.com/bensmrs/gendarme/issues")

(package
 (name gendarme)
 (synopsis "Libraries to marshal OCaml data structures")
 (description "This package provides common primitives to marshal OCaml data structures")
 (depends (ppxlib (>= 0.26.0))) ; This is currently needed because of ocaml/dune#13894
 (maintenance_intent "(latest)"))

(package
 (name gendarme-cbor)
 (synopsis "Libraries to marshal OCaml data structures (CBOR)")
 (description "This package allows to marshal OCaml data structures to CBOR")
 (maintenance_intent "(latest)")
 (depends
  (ppx_marshal_ext (= :version))
  (cbor (>= 0.3))))

(package
 (name gendarme-csv)
 (synopsis "Libraries to marshal OCaml data structures (CSV)")
 (description "This package allows to marshal OCaml data structures to CSV")
 (maintenance_intent "(latest)")
 (depends
  (ppx_marshal_ext (= :version))
  (csv (>= 2.3))))

(package
 (name gendarme-ezjsonm)
 (synopsis "Libraries to marshal OCaml data structures (JSON [Ezjsonm])")
 (description "This package allows to marshal OCaml data structures to JSON using Ezjsonm")
 (maintenance_intent "(latest)")
 (depends
  (ppx_marshal_ext (= :version))
  (ezjsonm (>= 1.1.0))))

(package
 (name gendarme-json)
 (synopsis "Libraries to marshal OCaml data structures (JSON metapackage)")
 (description "Metapackage for JSON marshalling using Gendarme")
 (allow_empty)
 (maintenance_intent "(latest)"))

(package
 (name gendarme-msgpack)
 (synopsis "Libraries to marshal OCaml data structures (MessagePack)")
 (description "This package allows to marshal OCaml data structures to MessagePack")
 (maintenance_intent "(latest)")
 (depends
  (ppx_marshal_ext (= :version))
  (msgpck (>= 1.1))))

(package
 (name gendarme-otoml)
 (synopsis "Libraries to marshal OCaml data structures (TOML [OTOML])")
 (description "This package allows to marshal OCaml data structures to TOML using OTOML")
 (maintenance_intent "(latest)")
 (depends
  (ppx_marshal_ext (= :version))
  (otoml (>= 0.9.2))))

(package
 (name gendarme-sexp)
 (synopsis "Libraries to marshal OCaml data structures (S-Expressions)")
 (description "This package allows to marshal OCaml data structures to S-Expressions")
 (maintenance_intent "(latest)")
 (depends
  (ppx_marshal_ext (= :version))
  (sexplib (>= v0.14.0))))

(package
 (name gendarme-to-ml)
 (synopsis "Libraries to marshal OCaml data structures (TOML [toml])")
 (description "This package allows to marshal OCaml data structures to TOML using toml")
 (maintenance_intent "(latest)")
 (depends
  (ppx_marshal_ext (= :version))
  (toml (>= 7.1.0))))

(package
 (name gendarme-toml)
 (synopsis "Libraries to marshal OCaml data structures (TOML metapackage)")
 (description "Metapackage for TOML marshalling using Gendarme")
 (allow_empty)
 (maintenance_intent "(latest)"))

(package
 (name gendarme-yaml)
 (synopsis "Libraries to marshal OCaml data structures (YAML)")
 (description "This package allows to marshal OCaml data structures to YAML")
 (maintenance_intent "(latest)")
 (depends
  (ppx_marshal_ext (= :version))
  (yaml (>= 3.0.1))))

(package
 (name gendarme-yojson)
 (synopsis "Libraries to marshal OCaml data structures (JSON [Yojson])")
 (description "This package allows to marshal OCaml data structures to JSON using Yojson")
 (maintenance_intent "(latest)")
 (depends
  (ppx_marshal_ext (= :version))
  (yojson (>= 1.6.0))))

(package
 (name ppx_marshal)
 (synopsis "Preprocessor extension to marshal OCaml types")
 (description "This package provides a preprocessor extension to automatically define marshallers for OCaml types")
 (maintenance_intent "(latest)")
 (depends
  (alcotest :with-test)
  (gendarme (= :version))
  (gendarme-cbor (and (= :version) :with-test))
  (gendarme-csv (and (= :version) :with-test))
  (gendarme-ezjsonm (and (= :version) :with-test))
  (gendarme-msgpack (and (= :version) :with-test))
  (gendarme-otoml (and (= :version) :with-test))
  (gendarme-sexp (and (= :version) :with-test))
  (gendarme-to-ml (and (= :version) :with-test))
  (gendarme-yaml (and (= :version) :with-test))
  (gendarme-yojson (and (= :version) :with-test))
  (ocaml (>= 4.13.0))
  (ppxlib (>= 0.26.0))))

(package
 (name ppx_marshal_ext)
 (synopsis "Preprocessor extension to simplify writing Gendarme encoders")
 (description "This package provides a preprocessor extension for lazy programmers to save a few lines of code when writing Gendarme encoders")
 (maintenance_intent "(latest)")
 (depends
  (gendarme (= :version))
  (ocaml (>= 4.13.0))
  (ppxlib (>= 0.26.0))))
