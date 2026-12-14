let _check (n : int) (f : float) (msg : string) =
  [%antithesis.guidance.always ((n : int) >= 0) "n is non-negative"];
  [%antithesis.guidance.always ((n : int) < 100) "n is small" { message : string = msg }];
  [%antithesis.guidance.always ((f : float) > 0.0) "f is positive"];
  [%antithesis.guidance.sometimes
    ((f : float) <= 100.0) "f is sometimes small" { f : float }];
  [%antithesis.guidance.sometimes
    ((16.0 : float) < f) "f is sometimes large" { f : float }]
;;
