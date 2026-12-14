open! Ppxlib

let () =
  Driver.add_arg
    "-antithesis-format"
    (String Assertion_collection.Format.set_default)
    ~doc:
      "NAME Format for details without a format attribute (default: json). Under json, a \
       detail of type t is converted with json_of_t; under any other format NAME, with \
       [[%NAME_of: t]] and [Antithesis_format.Name]."
;;

let () =
  Driver.add_arg
    "-antithesis-wrap-sites"
    (String Assertion_collection.Site_wrapper.set)
    ~doc:
      "EXTENSION Wrap every expanded site in [[%EXTENSION ...]], e.g. \
       debug_assert.debug, so that a later ppx can remove them from some builds."
;;

let () =
  let instrument =
    Driver.Instrument.V2.make
      (fun ctx str -> Assertion_collection.driver ctx str)
      ~position:Before
  in
  Driver.V2.register_transformation "antithesis" ~instrument
;;
