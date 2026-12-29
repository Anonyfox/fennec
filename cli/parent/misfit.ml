type t = { mutable tries : int }

let create () = { tries = 0 }
let is_over t = t.tries <- 0

let again t =
  if t.tries >= 4 then None
  else begin
    t.tries <- t.tries + 1;
    Some (0.075 *. (2. ** float_of_int t.tries))
  end

let%test "four times, each after twice as long, and anew with the next build" =
  let t = create () in
  let pauses = List.init 5 (fun _ -> again t) in
  is_over t;
  pauses = [ Some 0.15; Some 0.3; Some 0.6; Some 1.2; None ] && again t = Some 0.15
