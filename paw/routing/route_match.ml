(* HEAD is satisfied by a GET route (the responder strips the body downstream) *)
let meth_matches (want : Http.meth) (got : Http.meth) : bool = got = want || (want = Http.GET && got = Http.HEAD)

let%test "head matches get" = meth_matches Http.GET Http.HEAD
let%test "get not post" = not (meth_matches Http.GET Http.POST)
