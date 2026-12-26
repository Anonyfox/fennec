(* Burrowbook: a staff of three roles, and the book. `fennec routes` says who may open what.

     viewer    reads every den and changes none
     rep       has the dens of their own patch
     manager   has all of them, hands them over, and imports

   A den someone can't see is a 404 everywhere — the page, the publications (which carry only the
   rows a person may read) and the methods ("Not found") — never "forbidden", which would confirm it
   exists. Every write goes through the workflows (workflows/), which re-check the role on the server. *)

(* runs once at boot: link every workflow (the timeline's reactions, the morning nudge) and,
   in development only, the demo book (seed/demo.ml) *)
let setup () =
  if Fennec.is_dev then Demo.seed ()

let () = Fennec.serve ~on_start:setup [ Fennec.endpoint "book" [ Routes.book ] ]
