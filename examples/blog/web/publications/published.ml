(* what the magazine shows. A draft is no part of it, so none is ever sent to a reader *)
let access = public
let query () = Article.query ~where:Article.([%q draft = false]) ()
