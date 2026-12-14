(* On Linux, draws are unbuffered so that each one makes its own [getrandom] call, which lets
   Antithesis control every draw individually. *)
external getrandom_into : bytes -> unit = "antithesis_random_getrandom"

let bytes n =
  let buf = Bytes.create n in
  getrandom_into buf;
  buf
;;

let draw () = Bytes.get_int64_ne (bytes 8) 0

let int n =
  if n <= 0 then invalid_arg "Antithesis.Random.int: n must be positive";
  let n = Int64.of_int n in
  (* A word [x] (read as unsigned) lies in the bucket of [n] values starting at [x - r].
     Only buckets that fit below 2^64 are complete; words in the incomplete last bucket
     are rejected, so that every remainder is equally likely. *)
  let last_complete_bucket = Int64.sub (-1L) (Int64.pred n) in
  let rec loop () =
    let x = draw () in
    let r = Int64.unsigned_rem x n in
    if Int64.unsigned_compare (Int64.sub x r) last_complete_bucket > 0
    then loop ()
    else Int64.to_int r
  in
  loop ()
;;

let float n =
  if not (n > 0. && Float.is_finite n)
  then invalid_arg "Antithesis.Random.float: n must be positive and finite";
  let unit = Int64.to_float (Int64.shift_right_logical (draw ()) 11) *. 0x1p-53 in
  let x = unit *. n in
  (* [unit < 1], but the product can still round up to [n] when [n] is subnormal. *)
  if x < n then x else Float.pred n
;;

let choice = function
  | [] -> invalid_arg "Antithesis.Random.choice: empty list"
  | options -> List.nth options (int (List.length options))
;;
