let setup_complete ?details () = Raw.Setup_complete.write { details }
let send_event ~event_name ~data = Raw.Custom_event.write { event_name; data }
