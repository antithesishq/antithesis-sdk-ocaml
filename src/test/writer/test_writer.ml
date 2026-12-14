open! Stdlib
open Antithesis.Json.Primitives

(* Writes to the file named by [ANTITHESIS_SDK_LOCAL_OUTPUT] (see [dune]), rather than
   capturing. *)
let%expect_test "lines written by concurrent domains don't interleave" =
  (* Empty the file; the SDK appends to it. *)
  close_out (open_out "sdk.jsonl");
  (* Some records are longer than a channel's buffer. *)
  let long = String.make 100_000 'x' in
  let domains =
    List.init 4 (fun domain ->
      Domain.spawn (fun () ->
        for i = 1 to 200 do
          Antithesis.Lifecycle.send_event
            ~event_name:"write"
            ~data:
              [ "domain", json_of_int domain
              ; "i", json_of_int i
              ; "padding", json_of_string (if i mod 50 = 0 then long else "")
              ]
        done))
  in
  List.iter Domain.join domains;
  let lines =
    In_channel.with_open_bin "sdk.jsonl" In_channel.input_all
    |> String.split_on_char '\n'
    |> List.filter (fun line -> not (String.equal line ""))
  in
  let malformed =
    List.filter
      (fun line ->
         match Yojson.Safe.from_string line with
         | `Assoc [ ("write", `Assoc _) ] -> false
         | _ | (exception Yojson.Json_error _) -> true)
      lines
  in
  Printf.printf "%d lines, %d malformed\n" (List.length lines) (List.length malformed);
  [%expect {| 800 lines, 0 malformed |}]
;;
