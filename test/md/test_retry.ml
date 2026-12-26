open Md.Retry

let bounds =
  QCheck.Test.make ~name:"retry: random policies match repeated multiplication" ~count:2000
    QCheck.(make ~print:string_of_int Gen.(oneof_weighted [ (1, return 32928); (99, int_range 0 1_000_000) ]))
    (fun seed ->
      let r = Random.State.make [| seed |] in
      let f = Random.State.float r in
      let base = 1e-6 +. f 10. in
      let cap = base +. f 1000. and jitter = f 1. and factor = 1. +. f 2. in
      let max_attempts = Random.State.int r 100 in
      let p = policy ~base ~cap ~factor ~jitter ~max_attempts () in
      let n = Random.State.int r 200 and rand = f 3. -. 1. in
      let d = ref base in
      for _ = 1 to n do d := Float.min cap (!d *. factor) done;
      let got = delay p ~attempt:n ~rand and full = delay p ~attempt:n ~rand:0. in
      let expected = !d *. (1. -. jitter *. Float.max 0. (Float.min 1. rand)) in
      (* Seed 32928: inlining can fuse the final multiply and add in
         [at], rounding once instead of twice. Keep delay bounds exact. *)
      let deadline = at p ~attempt:n ~rand ~now:10. in
      (1. -. jitter) *. full <= got && got <= full && full <= cap
      && Float.abs (got -. expected) <= 1e-12 *. !d
      && Float.abs (deadline -. (10. +. got)) <= 2. *. Float.epsilon *. deadline
      && give_up p ~attempt:n = (n >= max_attempts))

let check name = QCheck.Test.make ~count:1 ~name QCheck.unit
let rejects f = match f () with _ -> false | exception Invalid_argument _ -> true

let invalid =
  check "retry: reject non-finite policy fields and invalid ranges" (fun () ->
      List.for_all
        (fun x ->
          rejects (fun () -> policy ~base:x ()) && rejects (fun () -> policy ~cap:x ())
          && rejects (fun () -> policy ~factor:x ()) && rejects (fun () -> policy ~jitter:x ()))
        [ Float.nan; Float.infinity; Float.neg_infinity ]
      && rejects (fun () -> policy ~base:0. ()) && rejects (fun () -> policy ~cap:0.25 ())
      && rejects (fun () -> policy ~factor:0.99 ()) && rejects (fun () -> policy ~max_attempts:(-1) ())
      && rejects (fun () -> policy ~jitter:(-0.1) ()) && rejects (fun () -> policy ~jitter:1.1 ()))

let extreme =
  check "retry: extreme attempts, slow growth and overflowing powers" (fun () ->
      let slow = policy ~factor:1.0001 () and flat = policy ~factor:1. ~jitter:1. () in
      let tiny = policy ~base:1e-310 ~cap:10. () in
      delay default ~attempt:min_int ~rand:0. = 0.5 && delay default ~attempt:max_int ~rand:0. = 30.
      && delay slow ~attempt:2000 ~rand:0. > 0.6 && delay slow ~attempt:max_int ~rand:0. = 30.
      && delay flat ~attempt:max_int ~rand:0. = 0.5 && delay flat ~attempt:max_int ~rand:1. = 0.
      && Float.abs (delay tiny ~attempt:1026 ~rand:0. -. Float.ldexp 1e-310 1026) < 1e-14
      && not (give_up default ~attempt:max_int) && give_up (policy ~max_attempts:0 ()) ~attempt:min_int)

let nonfinite =
  check "retry: random samples clamp and timestamps propagate" (fun () ->
      let d rand = delay default ~attempt:1 ~rand and time now = at default ~attempt:1 ~now ~rand:0. in
      d Float.nan = 1. && d Float.infinity = 0.5 && d Float.neg_infinity = 1.
      && Float.is_nan (time Float.nan) && time Float.infinity = Float.infinity
      && time Float.neg_infinity = Float.neg_infinity)

let () = QCheck_base_runner.run_tests_main [ bounds; invalid; extreme; nonfinite ]
