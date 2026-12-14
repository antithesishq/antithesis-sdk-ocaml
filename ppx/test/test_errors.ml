(* Always requires a message *)
let (_ : unit) = [%antithesis.always true]

(* Reachable does not take a condition *)
let (_ : unit) = [%antithesis.reachable true "message"]

(* Details are a record, not arguments *)
let n = 0
let (_ : unit) = [%antithesis.always (n >= 0) "message" n]
let (_ : unit) = [%antithesis.always (n >= 0) "message" ~(n : int)]

(* Every detail needs a type *)
let (_ : unit) = [%antithesis.always (n >= 0) "message" { n }]
let (_ : unit) = [%antithesis.always (n >= 0) "message" { n = n + 1 }]

(* Detail keys are plain names, and each appears once *)
module M = struct
  type t = { n : int }
end

let (_ : unit) = [%antithesis.always (n >= 0) "message" { M.n : int }]
let (_ : unit) = [%antithesis.always (n >= 0) "message" { n : int; n : int = 1 }]

(* The details record lists every detail *)
let r = { M.n = 1 }
let (_ : unit) = [%antithesis.always (n >= 0) "message" { r with n : int }]

(* Guidance must be annotated *)
let (_ : unit) = [%antithesis.guidance.always (n > 0) "message"]

(* Guidance must be int or float *)
let (_ : unit) = [%antithesis.guidance.always ((n : string) > 0) "message"]

(* Boolean guidance requires a record literal of named booleans *)
let (_ : unit) = [%antithesis.guidance.sometimes_all (true && false) "message"]

(* Boolean guidance record fields must be unqualified labels *)
let (_ : unit) = [%antithesis.guidance.always_some { M.b = true } "message"]

(* A detail can only name one format, whether on its type or its value *)
let (_ : unit) = [%antithesis.reachable "message" { n : (int[@sexp] [@jsonaf]) }]

let (_ : unit) =
  [%antithesis.reachable "message" { n : (int[@sexp] [@antithesis.format mine]) }]
;;

let (_ : unit) = [%antithesis.reachable "message" { n : (int[@sexp]) = n [@jsonaf] }]

(* So can a details record and a site *)
let (_ : unit) = [%antithesis.reachable "message" { n : int } [@sexp] [@yojson]]
let (_ : unit) = [%antithesis.reachable "message" { n : int }] [@sexp] [@yojson]

(* Format names must be lowercase identifiers *)
let (_ : unit) =
  [%antithesis.reachable "message" { n : (int[@antithesis.format "Mine"]) }]
;;

(* The json format only converts named types and tuples *)
let (_ : unit) = [%antithesis.reachable "message" { f : int -> int = Fun.id }]
let (_ : unit) = [%antithesis.reachable "message" { v : [ `A ] = `A }]

(* A tuple's components must be all labeled, or all unlabeled *)
let (_ : unit) = [%antithesis.reachable "message" { t : x:int * int = ~x:1, 2 }]

(* Format attributes take no payload *)
let (_ : unit) = [%antithesis.reachable "message" { n : (int[@sexp foo]) }]

(* [setup_complete] takes nothing but a details record *)
let (_ : unit) = [%antithesis.setup_complete "name"]

(* An event's details follow its name *)
let (_ : unit) = [%antithesis.event { n : int }]
