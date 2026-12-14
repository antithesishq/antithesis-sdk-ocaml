open! Stdlib

module Writer = struct
  (* Inside Antithesis, [ANTITHESIS_OUTPUT_DIR] points to a directory where the SDK writes
     [sdk.jsonl]. Outside Antithesis, [ANTITHESIS_SDK_LOCAL_OUTPUT] can be set to a file
     path so that assertions and lifecycle events are logged locally — useful for viewing
     the assertion catalog or running [Sometimes] checks during regular testing.

     Other Antithesis SDKs (Rust, Go, Python, Java, C++, .NET) all support the
     [ANTITHESIS_SDK_LOCAL_OUTPUT] convention. *)
  let output_path =
    (* An empty variable counts as unset. *)
    let getenv var =
      match Sys.getenv_opt var with
      | Some "" | None -> None
      | Some value -> Some value
    in
    match getenv "ANTITHESIS_OUTPUT_DIR" with
    | Some dir -> Some (Filename.concat dir "sdk.jsonl")
    | None -> getenv "ANTITHESIS_SDK_LOCAL_OUTPUT"
  ;;

  (* Opened when the program starts, so that domains never race to open it. If it can't be
     opened, the SDK says so once and is disabled, rather than failing the program. *)
  let output =
    Option.bind output_path (fun path ->
      match open_out_gen [ Open_wronly; Open_append; Open_creat ] 0o666 path with
      | out -> Some out
      | exception Sys_error message ->
        (* [message] names [path]. *)
        prerr_endline ("Antithesis SDK: output disabled: " ^ message);
        None)
  ;;

  let enabled = Option.is_some output

  (* Held while writing a line. The channel's own lock isn't enough: it's released while
     a write blocks if the runtime has pending actions, e.g. another domain's GC, so lines
     longer than the space left in its buffer could interleave. *)
  let mutex = Mutex.create ()

  (* Set by [For_testing.capture]. *)
  let capturing : (string -> unit) option ref = ref None

  let write serialize x =
    match !capturing with
    | Some on_emit -> on_emit (Json.Serializer.to_string serialize x)
    | None ->
      Option.iter
        (fun out ->
           (* Each line is written whole, under [mutex], so lines written by different
              domains or threads don't interleave. A line longer than the channel's buffer
              (64 KiB) still reaches the file in several [write]s, which other processes
              appending to it could interleave with.

              Write errors are ignored, so that they never fail the program. *)
           let line = Json.Serializer.to_string serialize x ^ "\n" in
           try
             Mutex.protect mutex (fun () ->
               output_string out line;
               flush out)
           with
           | Sys_error _ -> ())
        output
  ;;

  module For_testing = struct
    let capture f ~on_emit =
      let saved = !capturing in
      capturing := Some on_emit;
      Fun.protect f ~finally:(fun () -> capturing := saved)
    ;;
  end
end

module S = Json.Serializer

let serialize_fields fields =
  S.object_ (fun fs -> List.iter (fun (key, value) -> S.field key value fs) fields)
;;

let serialize_location (location : Lexing.position) =
  S.object_ (fun fs ->
    S.field "class" (S.string "") fs;
    S.field "function" (S.string "") fs;
    S.field "file" (S.string location.pos_fname) fs;
    S.field "begin_line" (S.int location.pos_lnum) fs;
    S.field "begin_column" (S.int (location.pos_cnum - location.pos_bol + 1)) fs)
;;

module Assert = struct
  module Type = struct
    type t =
      | Always
      | Always_or_unreachable
      | Sometimes
      | Reachable
      | Unreachable
  end

  type t =
    { location : Lexing.position
    ; mutable hit : bool
    ; assert_type : Type.t
    ; message : string
    ; condition : bool
    ; details : (string * Json.value) list
    ; emitted_true : bool Atomic.t
    ; emitted_false : bool Atomic.t
    }

  let serialize t =
    let { location
        ; hit
        ; assert_type
        ; message
        ; condition
        ; details
        ; emitted_true = _
        ; emitted_false = _
        }
      =
      t
    in
    let must_hit =
      match assert_type with
      | Always | Sometimes | Reachable -> true
      | Always_or_unreachable | Unreachable -> false
    in
    let display_type =
      match assert_type with
      | Always -> "Always"
      | Sometimes -> "Sometimes"
      | Reachable -> "Reachable"
      | Unreachable -> "Unreachable"
      | Always_or_unreachable -> "AlwaysOrUnreachable"
    in
    let assert_type =
      match assert_type with
      | Always | Always_or_unreachable -> "always"
      | Sometimes -> "sometimes"
      | Reachable | Unreachable -> "reachability"
    in
    S.object_ (fun fs ->
      S.field
        "antithesis_assert"
        (S.object_ (fun fs ->
           S.field "hit" (S.bool hit) fs;
           S.field "must_hit" (S.bool must_hit) fs;
           S.field "assert_type" (S.string assert_type) fs;
           S.field "display_type" (S.string display_type) fs;
           S.field "message" (S.string message) fs;
           S.field "condition" (S.bool condition) fs;
           S.field "id" (S.string message) fs;
           S.field "location" (serialize_location location) fs;
           match details with
           | [] -> ()
           | _ -> S.field "details" (serialize_fields details) fs))
        fs)
  ;;

  let write = Writer.write serialize
end

module Setup_complete = struct
  type t = { details : (string * Json.value) list option }

  let serialize { details } =
    S.object_ (fun fs ->
      S.field
        "antithesis_setup"
        (S.object_ (fun fs ->
           S.field "status" (S.string "complete") fs;
           Option.iter
             (fun details -> S.field "details" (serialize_fields details) fs)
             details))
        fs)
  ;;

  let write = Writer.write serialize
end

module Custom_event = struct
  type t =
    { event_name : string
    ; data : (string * Json.value) list
    }

  let serialize { event_name; data } =
    S.object_ (fun fs -> S.field event_name (serialize_fields data) fs)
  ;;

  let write = Writer.write serialize
end

module Guidance = struct
  module Kind = struct
    type t =
      | Numeric
      | Boolean

    let to_string = function
      | Numeric -> "numeric"
      | Boolean -> "boolean"
    ;;
  end

  module Data = struct
    type t =
      | Numeric_int of
          { left : int
          ; right : int
          }
      | Numeric_float of
          { left : float
          ; right : float
          }
      | Boolean of (string * bool) list

    let serialize t =
      S.object_ (fun fs ->
        match t with
        | Numeric_int { left; right } ->
          S.field "left" (S.int left) fs;
          S.field "right" (S.int right) fs
        | Numeric_float { left; right } ->
          S.field "left" (S.float left) fs;
          S.field "right" (S.float right) fs
        | Boolean named_bools ->
          List.iter (fun (name, value) -> S.field name (S.bool value) fs) named_bools)
    ;;
  end

  type t =
    { location : Lexing.position
    ; message : string
    ; maximize : bool
    ; hit : bool
    ; kind : Kind.t
    ; data : Data.t option
    }

  let serialize { location; message; maximize; hit; kind; data } =
    S.object_ (fun fs ->
      S.field
        "antithesis_guidance"
        (S.object_ (fun fs ->
           Option.iter (fun data -> S.field "guidance_data" (Data.serialize data) fs) data;
           S.field "guidance_type" (S.string (Kind.to_string kind)) fs;
           S.field "message" (S.string message) fs;
           S.field "id" (S.string message) fs;
           S.field "location" (serialize_location location) fs;
           S.field "maximize" (S.bool maximize) fs;
           S.field "hit" (S.bool hit) fs))
        fs)
  ;;

  let write = Writer.write serialize
end
