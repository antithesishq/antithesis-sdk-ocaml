(** Signal to Antithesis that setup is complete.

    Emits a message of the form:
    {v
      {
        "antithesis_setup": {
          "status": "complete",
          "details": { ... }
        }
      }
    v}

    [details] are the fields of the details object, which is omitted if [details] isn't
    given. *)
val setup_complete : ?details:(string * Json.value) list -> unit -> unit

(** Send a custom event to Antithesis.

    Emits a message of the form:
    {v
      {
        "{event_name}": { ... }
      }
    v}

    [event_name] is the top-level key in the emitted JSON, and [data] are the fields of
    the object under it. *)
val send_event : event_name:string -> data:(string * Json.value) list -> unit
