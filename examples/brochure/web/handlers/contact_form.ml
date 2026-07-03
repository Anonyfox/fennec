(* The contact form model — ONE Sift codec, the single source of truth for the /contact form. It lives
   right beside the form it serves (contact.mlx, same lib): a brochure has no data layer, so there is no
   `store/` to file it under. The handler validates a POST with [Form.read Contact_form.codec], and stamps
   the <input> HTML5 constraints straight off the same codec via [Form.input_attrs Contact_form.Fields.<field>].
   The refinements live ONCE here as attributes:
     [@trim]       — normalize surrounding whitespace before validating
     [@non_empty]  — reject a blank (→ the input gets `required`)
     [@email]      — validate email shape (→ the input gets `type="email"`)
     [@max_len n]  — cap the length (→ `maxlength="n"`)
   [@@deriving model] generates the codec + the typed [Fields] handles. Tighten a [@max_len] or rename a
   field and server validation and the browser's native attrs move together — there is no second copy to
   drift. (A brochure has no client SPA form; were there one, [Form.signal Contact_form.codec] would give
   it the SAME validation reactively, offline.) *)
type t = {
  name : string [@trim] [@non_empty] [@max_len 60];
  email : string [@trim] [@non_empty] [@email] [@max_len 120];
  message : string [@trim] [@non_empty] [@max_len 2000];
}
[@@deriving model]
