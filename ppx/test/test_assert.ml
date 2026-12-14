let _check (n : int) (msg : string) =
  [%antithesis.always (n >= 0) "n is non-negative"];
  [%antithesis.sometimes (n > 0) "n is sometimes positive" { n : int }];
  [%antithesis.always_or_unreachable (n < 100) "n is small" { n : int; msg : string }];
  [%antithesis.reachable "reached the end of check" { doubled : int = n * 2 }];
  if false then [%antithesis.unreachable "unreachable branch"]
;;
