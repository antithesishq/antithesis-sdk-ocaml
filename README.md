# Antithesis OCaml SDK

This library provides functions for OCaml programs to configure the
[Antithesis](https://antithesis.com) platform. It contains three kinds of functionality:

- Assertions that let you define test properties about your software or workload.
- Randomness functions for requesting randomness from the Antithesis platform.
- Lifecycle functions that tell the Antithesis environment that particular test phases or
  milestones have been reached.

It is split into two opam packages:

- `antithesis`: the SDK library (`Antithesis.Assertion`, `Antithesis.Random`,
  `Antithesis.Lifecycle`, and `Antithesis.Json` for building JSON values), plus
  `antithesis.format`, which converts trees from yojson, jsonaf and sexplib0 to JSON for
  the ppx. `antithesis` itself has no dependencies; each converter in
  `antithesis.format` is built only if its library is installed.
- `ppx_antithesis`: syntax for assertions, guidance and events. Each assertion site is
  declared when its module is initialized, which catalogs it so that Antithesis can report
  assertions that were never hit.

## Installing

```sh
opam install antithesis ppx_antithesis
```

## Usage

```ocaml
let () =
  [%antithesis.setup_complete];
  let n = Antithesis.Random.int 100 in
  [%antithesis.always (n >= 0) "n is non-negative" { n : int }];
  [%antithesis.sometimes (n > 50) "n is sometimes large"];
  [%antithesis.guidance.always ((n : int) < 100) "n stays below 100"];
  [%antithesis.event "checkpoint" { n : int; doubled : int = n * 2 }]
```

with `(preprocess (pps ppx_antithesis))` in your dune stanza.

### Details

Every extension takes an optional record of details at the end:

```ocaml
[%antithesis.always (List.mem x xs) "x is present" { x : int; count : int = List.length xs }]
[%antithesis.event "checkpoint" { n : int }]
[%antithesis.setup_complete { nodes : int = List.length nodes }]
```

Each field needs a type: `key : t = expr`, or `key : t` for the value `key` (`key = (expr :
t)` works too). Each one is converted to JSON in a *format*. The default, `json`, converts
a field of type `t` with a function `json_of_t : t -> Antithesis.Json.value`, built from
the type's names: `M.t` uses
`M.json_of_t`, `int option list` uses `json_of_list (json_of_option json_of_int)`, a
tuple becomes an array, and a labeled tuple (`x:int * y:int`) becomes an object keyed by
its labels. The standard library's types are covered out of the box. Your own
types need a `json_of_t`, written by hand:

```ocaml
type point = { x : int; y : int }

let json_of_point { x; y } =
  let open Antithesis.Json.Serializer in
  object_ (fun fields ->
    field "x" (int x) fields;
    field "y" (int y) fields)
```

or bridged from a converter you already have:

```ocaml
let json_of_t t = Antithesis_format.Yojson.serialize (yojson_of_t t)
```

The conversion runs at the call site each time the site is evaluated (while the SDK is
enabled), so a field's value can be a local value; the converted value is only written out
when a record is written.

The other formats, `yojson`, `jsonaf` and `sexp`, are opt-in. A field `x : t` under one of
them, say `f`, becomes roughly

```ocaml
( "x"
, Antithesis_format.F.serialize
    ((let open! Antithesis_format.F.Primitives in [%f_of: t]) x) )
```

`[%f_of: t]` is expanded by your own deriver, so add it to `pps`: `ppx_yojson_conv` for
`yojson`, `ppx_jsonaf_conv` for `jsonaf`, `ppx_sexp_conv` for `sexp`. Converters for
primitive types (`int`, `string`, `list`, ...) are always in scope; other types need their
own, e.g. from `[@@deriving yojson_of]`.

To pick a format other than `json`, from the most specific place to the least:

- for one field, put an attribute on its type, `{ x : t [@sexp] }` (which ocamlformat
  prints as `{ x : (t[@sexp]) }`), or on its value, `{ x : t = expr [@sexp] }`, but not
  both;
- for every field of a record, put it after the record, `{ x : t; y : u } [@sexp]`;
- for every field at a site, put it on the extension: `[%antithesis.always ...] [@sexp]`;
- for a whole library, pass `-antithesis-format=NAME` to the ppx:
  `(pps ppx_antithesis ppx_sexp_conv -antithesis-format=sexp)`.

The most specific one wins.

`[@json]`, `[@yojson]`, `[@jsonaf]` and `[@sexp]` name the formats `antithesis.format`
provides; `[@antithesis.format NAME]` names any other. Formats are looked up as
`Antithesis_format.Name` wherever the detail is written, so you can add or replace one by
shadowing that module:

```ocaml
module Antithesis_format = struct
  include Antithesis_format

  (* Sexps as their usual text, rather than as nested arrays. *)
  module Sexp = struct
    include Sexp

    let serialize sexp = Antithesis.Json.serialize (`String (Sexplib0.Sexp.to_string sexp))
  end
end
```

A new format `NAME` needs a module with `serialize` and `Primitives` (see
`Antithesis_format.S`), and a ppx that expands `[%NAME_of: t]`.

### Removing sites from some builds

`-antithesis-wrap-sites=EXTENSION` wraps every expanded site (assertions, guidance, events
and `setup_complete`) in `[%EXTENSION ...]`, for a ppx later in the same `pps` list to
expand, e.g. one that keeps the site only in debug builds.

Catalog declarations aren't wrapped: every site is still catalogued when its module
is initialized. If a build that drops sites runs in Antithesis, its `always`, `sometimes`
and `reachable` assertions are reported as never hit.

## Randomness

`Antithesis.Random` provides `bytes n`, `int n` (uniform in `[0, n)`),
`float n` (in `[0.0, n)`) and `choice list`. On Linux, it calls `getrandom(2)`
directly so Antithesis can control each draw.

Each call draws afresh, so use values straight away: don't keep them for later, or seed a
pseudo-random generator with them, or Antithesis can't vary them when it branches the
simulation.

OCaml's own `Stdlib.Random` is such a generator, and Antithesis has no way to configure it:
it's seeded once (with a fixed seed by default, or from the system with
`Random.self_init`), and every later value follows from that seed. Use `Antithesis.Random`
for any choice you want Antithesis to explore.

## Output

Inside Antithesis, the SDK writes one JSON object per line to
`$ANTITHESIS_OUTPUT_DIR/sdk.jsonl`. Outside
Antithesis, set `ANTITHESIS_SDK_LOCAL_OUTPUT` to a file path to log assertions and events
locally. An empty variable counts as unset. With neither set, nothing is written, and sites
expanded by `ppx_antithesis` skip evaluating their conditions and details. Hand-written
calls can check `Antithesis.enabled` to do the same, and can pass details and event data
as lists of fields whose values are `Antithesis.Json.value`s, which are only run when a
record is written:

```ocaml
Antithesis.Lifecycle.send_event
  ~event_name:"checkpoint"
  ~data:Antithesis.Json.Primitives.[ "n", json_of_int n; "name", json_of_string name ]
```

To build them with another library's converters instead, `Antithesis_format.fields`
serializes every value in a list with a given format:

```ocaml
Antithesis.Lifecycle.send_event
  ~event_name:"checkpoint"
  ~data:(Antithesis_format.fields (module Antithesis_format.Jsonaf) [ "n", [%jsonaf_of: int] n ])
```

A single JSON value that's already data (e.g. a `Jsonaf.t`, which is the same type as
`Antithesis.Json.t`) can be passed with `Antithesis.Json.serialize`.

If the output file can't be opened, the SDK prints a warning to stderr and writes nothing.
Errors while writing are ignored.

`ANTITHESIS_CATALOG_INCLUDE` and `ANTITHESIS_CATALOG_EXCLUDE` take comma-separated source
path prefixes and limit which assertions declared by the ppx are catalogued.
