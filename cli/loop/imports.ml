type t = (string * Digest.t option) list

(* the magic number, as long in all of them *)
let first = 12
let after_value text at = at + Marshal.total_size (Bytes.unsafe_of_string text) at
let failing what f = try f () with Invalid_argument _ | Failure _ | End_of_file | Not_found -> failwith ("this is not a compiled " ^ what)

(* what it is read as is not checked by anybody else *)
let is_list it =
  let is_string it = Obj.is_block it && Obj.tag it = Obj.string_tag in
  let is_digest it = Obj.is_int it || (Obj.tag it = 0 && Obj.size it = 1 && is_string (Obj.field it 0) && String.length (Obj.obj (Obj.field it 0)) = 16) in
  let is_pair it = Obj.is_block it && Obj.tag it = 0 && Obj.size it = 2 && is_string (Obj.field it 0) && is_digest (Obj.field it 1) in
  let rec go it = Obj.is_int it || (Obj.size it = 2 && is_pair (Obj.field it 0) && go (Obj.field it 1)) in
  go it

let list it : t = if is_list it then Obj.obj it else failwith "a list"

(* The name with the signature; the list; what else is said of it. *)
let of_interface text = failing "interface" (fun () -> list (Marshal.from_string text (after_value text first)))

let in_interface text (it : t) =
  let at = after_value text first in
  let rest = after_value text at in
  String.concat "" [ String.sub text 0 at; Marshal.to_string it []; String.sub text rest (String.length text - rest) ]

(* The code; and where the position behind the magic number says so, all about it in one record. *)
let about_code text =
  let at = Int32.to_int (String.get_int32_be text first) in
  let about : Obj.t = Marshal.from_string text at in
  (at, about)

let its_list = 4
let of_code text = failing "module" (fun () -> let _, about = about_code text in list (Obj.field about its_list))

let in_code text (it : t) =
  let at, about = about_code text in
  (* The compiler says some of it in two places and writes it once. So what stays the same is the same one. *)
  let before = Hashtbl.create 64 in
  List.iter (fun ((name, _) as pair) -> Hashtbl.replace before name pair) (list (Obj.field about its_list));
  let one ((name, digest) as pair) = match Hashtbl.find_opt before name with Some ((_, its) as same) when its = digest -> same | Some (name, _) -> (name, digest) | None -> pair in
  Obj.set_field about its_list (Obj.repr (List.map one it));
  String.sub text 0 at ^ Marshal.to_string about []

(* ---- *)

let renewed (before : t) ~now =
  let found = Hashtbl.create 64 in
  (* What has no digest was only named, and nobody goes back to that. *)
  let rec add (name, digest) =
    if digest <> None && Option.join (Hashtbl.find_opt found name) = None then
      match now name with
      | None -> Hashtbl.replace found name digest
      | Some its -> Hashtbl.replace found name (List.assoc name its); List.iter add its
  in
  List.iter (fun (name, digest) -> if digest = None then Hashtbl.replace found name None) before;
  List.iter add before;
  let itself, others =
    match before with
    (* an interface has itself in front, wherever it would stand *)
    | (a, _) :: (b, _) :: _ when a < b -> ([ (a, Hashtbl.find found a) ], fun name -> name <> a)
    | _ -> ([], Fun.const true)
  in
  itself @ (Hashtbl.fold (fun name digest all -> if others name then (name, digest) :: all else all) found [] |> List.sort (fun (a, _) (b, _) -> String.compare b a))

let has_lost ~before ~now =
  let there = Hashtbl.create 64 in
  List.iter (fun (name, digest) -> if digest <> None then Hashtbl.replace there name ()) now;
  List.exists (fun (name, digest) -> digest <> None && not (Hashtbl.mem there name)) before

let%fixture d c = Some (String.make 16 c)

let%test "one that is another, and what it goes back to now" =
  let before = [ ("Unit", None); ("Page", d 'p'); ("Card", d 'c'); ("Base", d 'b') ] in
  let now = function "Card" -> Some [ ("Card", d 'C'); ("Item", d 'i'); ("Folder", None); ("Base", d 'b') ] | "Item" -> Some [ ("Item", d 'I') ] | _ -> None in
  renewed before ~now = [ ("Unit", None); ("Page", d 'p'); ("Item", d 'I'); ("Card", d 'C'); ("Base", d 'b') ]
  && renewed (("Alpha", d 'a') :: before) ~now = ("Alpha", d 'a') :: renewed before ~now
  && has_lost ~before ~now:(List.filter (fun (name, _) -> name <> "Card") before) && not (has_lost ~before ~now:(renewed before ~now))
