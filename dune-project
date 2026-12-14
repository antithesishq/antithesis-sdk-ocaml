(lang dune 3.11)

(name antithesis)

(generate_opam_files true)

(source
 (github antithesishq/antithesis-sdk-ocaml))

(homepage "https://antithesis.com")

(authors "Antithesis")

(maintainers "Antithesis")

(license MIT)

(package
 (name antithesis)
 (synopsis "OCaml SDK for the Antithesis autonomous software testing platform")
 (description
  "Assertions, guidance, lifecycle events and randomness for programs tested in Antithesis. The antithesis.format library provides the formats for ppx_antithesis details: the built-in json format, and converters for trees from yojson, jsonaf and sexplib0, each built only if its library is installed.")
 (depends
  (ocaml
   (>= 5.1))
  (ppx_expect
   (and
    :with-test
    (>= v0.17)
    (< v0.18)))
  (yojson
   (and
    :with-test
    (>= 2.0))))
 (depopts yojson ppx_yojson_conv_lib jsonaf sexplib0))

(package
 (name ppx_antithesis)
 (synopsis "Syntax for Antithesis assertions, guidance and events")
 (description
  "Rewrites [%antithesis.always ...] and friends into calls to the Antithesis SDK, cataloging each assertion so Antithesis can report assertions that were never hit. Details are converted with json_of_t functions by default, with the standard library's types built in, or by the user's own deriver for the yojson, jsonaf and sexp formats.")
 (depends
  (ocaml
   (>= 5.1))
  (antithesis
   (= :version))
  (ppxlib
   (>= 0.36))
  (ppx_expect
   (and
    :with-test
    (>= v0.17)
    (< v0.18)))
  (ppx_sexp_conv
   (and
    :with-test
    (>= v0.17)
    (< v0.18)))
  (ppx_yojson_conv
   (and
    :with-test
    (>= v0.17)
    (< v0.18)))
  (ppx_yojson_conv_lib
   (and
    :with-test
    (>= v0.17)
    (< v0.18)))
  (sexplib0
   (and
    :with-test
    (>= v0.17)
    (< v0.18)))
  (yojson
   (and
    :with-test
    (>= 2.0)))))
