(* The rows of the dens table for the same query, filtered and sorted, of all its pages. The importer reads this sheet back exactly, and
   a cell that looks like a formula is none in it. *)
let access = signed_in

let get conn =
  let me = Accounts.signed_in ~conn () in
  let dens = View.Dens.all ~me ~default:(Access.default_owner me) (View.of_query (Conn.query_params conn)) (Den.where (Access.visible me)) in
  let foxes_of den = Fox.where ~sort:Fox.([%sort name asc]) Fox.([%q den = den]) in
  Paw.download ~content_type:Paw.Csv.content_type ~filename:"burrowbook-dens.csv" (Sheet.export ~foxes_of dens) conn
