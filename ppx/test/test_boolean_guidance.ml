let _check (b : bool) (n : int) (m : int) (msg : string) =
  [%antithesis.guidance.always_some
    { b; b2 = b; b3 = n > m } "one is always true" { msg : string }];
  [%antithesis.guidance.sometimes_all
    { b; b2 = b; b3 = n <= m; b4 = String.equal msg "hello" } "sometimes all are true"]
;;
