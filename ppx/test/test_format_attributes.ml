(* Where a format attribute can go, and which one wins. Not compiled: nothing here
   expands [[%sexp_of: t]] or [[%yojson_of: t]]. *)
let _check (n : int) (s : string) =
  (* On a field's type, or on its value *)
  [%antithesis.event
    "fields" { by_type : (int[@sexp]); by_value : int = n [@sexp]; plain : string = s }];
  (* On the whole details record, for every field without its own attribute *)
  [%antithesis.event "record" { n : int; s : (string[@json]) } [@sexp]];
  (* On the extension node, for every field without its own or a record attribute *)
  [%antithesis.event "site" { n : int; s : (string[@json]) }] [@sexp];
  (* A record attribute beats a site attribute *)
  [%antithesis.event "both" { n : int } [@yojson]] [@sexp];
  (* [@antithesis.format name] names any format *)
  [%antithesis.event "named" { n : (int[@antithesis.format jsonaf]) }]
;;
