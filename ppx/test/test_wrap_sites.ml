(* Preprocessed with [-antithesis-wrap-sites wrap_me]: every site is wrapped in
   [[%wrap_me ...]]. *)
let _check (n : int) =
  [%antithesis.always (n >= 0) "n is non-negative"];
  [%antithesis.guidance.sometimes ((n : int) > 10) "n is sometimes large"];
  [%antithesis.event "checkpoint"];
  [%antithesis.setup_complete]
;;
