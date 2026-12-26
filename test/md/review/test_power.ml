open Md

(* 2^-1022 * 2^1024 is exactly 4. With zero jitter both bounds equal 4. *)
let () =
  let p = Retry.policy ~base:Float.min_float ~factor:2. ~cap:8. ~jitter:0. () in
  let d = Retry.delay p ~attempt:1024 ~rand:0. in
  if d <> 4. then failwith (Printf.sprintf "expected 4 seconds, got %.17g" d)
