(* Renders fur_html.ml from {!Fur_html_spec}: one labeled function per element, for hand-written .ml
   (the .mlx JSX path never calls these — the ppx lowers straight to [Fur.h]). The attributes cons onto
   the spread tail in spec order, so the vnode is identical to what the ppx builds. *)
open Fur_html_spec

(* helper names end in "_": the elements <s>, <i>, <b> would shadow bare ones *)
let helper = function Str -> "s_" | Int -> "i_" | Num -> "n_" | Bool -> "b_" | Booleanish -> "bb_" | Event -> "e_"
let shared = globals @ events

let chain attrs tail =
  List.fold_right (fun a acc -> Printf.sprintf "%s %S %s @@ " (helper a.kind) a.name a.label ^ acc) attrs tail

let () =
  print_string
    {|(* GENERATED from fur_html_spec.ml by gen/gen.ml — edit the spec, not this file.
   Typed HTML for hand-written .ml: per-element labeled attrs + value types (an unknown attribute is a
   compile error). Escape hatch: ?attrs / Fur.h. The .mlx JSX path does not call these: the fur ppx
   lowers elements straight to Fur.h from the same table. *)

let s_ n v tl = match v with Some v -> Fur.attr n v :: tl | None -> tl
let i_ n v tl = match v with Some v -> Fur.attr n (string_of_int v) :: tl | None -> tl
(* an SVG number or length: int, float or string *)
let n_ n v tl = match v with Some v -> Fur.attr n (Fur.num v) :: tl | None -> tl

(* a boolean attribute present == true renders as [name="name"] (checked="checked") and is absent when
   false: the value MUST be non-empty, since the reconciler sets [checked]/[value] as live DOM
   properties via [x.checked = (v <> "")] *)
let b_ n v tl = match v with Some true -> Fur.attr n n :: tl | _ -> tl
(* an enumerated true/false attribute (draggable): always written out, "true" or "false" *)
let bb_ n v tl = match v with Some v -> Fur.attr n (if v then "true" else "false") :: tl | None -> tl
let e_ ev v tl = match v with Some f -> Fur.on ev f :: tl | None -> tl

|};
  let params = String.concat " " (List.map (fun a -> a.label) shared) in
  Printf.printf "let shared %s tl =\n  %stl\n\n" params (chain shared "");
  List.iter
    (fun el ->
      let labels = String.concat " " (List.map (fun a -> "?" ^ a.label) (shared @ el.own)) in
      (* an SVG element's function is svg_<tag> ([svg_text], [svg_use]): bare, they'd shadow everyday names *)
      let fn = if is_svg el.tag && el.tag <> "svg" then "svg_" ^ el.tag else el.tag in
      Printf.printf "let %s ?key %s ?(attrs = []) (%s : Fur.vnode list) : Fur.vnode =\n  Fur.h ?key %S (shared %s (%sattrs)) %s\n\n"
        fn labels (if el.void then "_" else "children") el.tag params (chain el.own "") (if el.void then "[]" else "children"))
    (elements @ svg_elements)
