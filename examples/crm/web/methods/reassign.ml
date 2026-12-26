(* A manager hands dens to another owner: the [ids] picked on the page, or, when [matching] is a view's query string, every den that view
   matches, evaluated again on the server ([Book.targets]). Answers how many changed hands. *)
let access = may ~why:"Only a manager hands dens over" Access.manage
let call ~(ids : string list) ~(matching : string) ~(to_ : string) me : int = List.length (Book.reassign me ids matching to_)
