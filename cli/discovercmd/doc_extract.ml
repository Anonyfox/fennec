open Ppxlib
open Discover_model

let comment (a : attribute) =
  match a.attr_payload with
  | PStr [ { pstr_desc = Pstr_eval ({ pexp_desc = Pexp_constant (Pconst_string (s, _, _)); _ }, _); _ } ] -> Some (String.trim s)
  | _ -> None

let doc_text attrs = List.find_map (fun (a : attribute) -> if a.attr_name.txt = "ocaml.doc" then comment a else None) attrs

(* An interface without what stands from one [(**/**)] to the next. That is for other modules of the same package, and odoc renders
   nothing of it. *)
let shown (sg : signature) =
  let hidden = ref false in
  List.filter
    (fun (it : signature_item) ->
      match it.psig_desc with
      | Psig_attribute a when comment a = Some "/*" -> hidden := not !hidden; false
      | _ -> not !hidden)
    sg

let line loc = loc.Location.loc_start.pos_lnum

let type_string ty = Format.asprintf "%a" Pprintast.core_type ty

let value_signature (vd : value_description) =
  Some (Printf.sprintf "val %s : %s" vd.pval_name.txt (type_string vd.pval_type))

let module_type_summary = function
  | Pmty_signature _ -> Some "module : sig ..."
  | Pmty_ident lid -> Some (Format.asprintf "module : %a" Pprintast.longident lid.txt)
  | _ -> Some "module"

(* A functor's result, by the name the library's own interfaces use for it ([Driver.Make]): the file it
   is declared in (its docs live there) and its [sig … end]. *)
type functors = string -> (string * signature) option

let no_functors : functors = fun _ -> None

let rec signature_items ?(functors = no_functors) ~package ~library ~root ~path file (sg : signature) =
  List.concat_map
    (fun (it : signature_item) ->
      match it.psig_desc with
      | Psig_value vd ->
        let full = String.concat "." (root :: path @ [ vd.pval_name.txt ]) in
        [
          {
            id = "api:" ^ full;
            package;
            library;
            path = full;
            kind = Value;
            signature = value_signature vd;
            doc = doc_text vd.pval_attributes;
            source = Source_ref.make ~path:file ~line:(line vd.pval_loc) ();
          };
        ]
      | Psig_type (_, tds) | Psig_typesubst tds ->
        List.map
          (fun td ->
            let full = String.concat "." (root :: path @ [ td.ptype_name.txt ]) in
            {
              id = "api:" ^ full;
              package;
              library;
              path = full;
              kind = Type;
              signature = Some (Printf.sprintf "type %s" td.ptype_name.txt);
              doc = doc_text td.ptype_attributes;
              source = Source_ref.make ~path:file ~line:(line td.ptype_loc) ();
            })
          tds
      | Psig_exception te ->
        let full =
          String.concat "." (root :: path @ [ te.ptyexn_constructor.pext_name.txt ])
        in
        let doc =
          match doc_text te.ptyexn_constructor.pext_attributes with
          | Some _ as d -> d
          | None -> doc_text te.ptyexn_attributes
        in
        [
          {
            id = "api:" ^ full;
            package;
            library;
            path = full;
            kind = Exception;
            signature = Some ("exception " ^ te.ptyexn_constructor.pext_name.txt);
            doc;
            source = Source_ref.make ~path:file ~line:(line te.ptyexn_loc) ();
          };
        ]
      | Psig_module md ->
        let name = Option.value md.pmd_name.txt ~default:"_" in
        let full = String.concat "." (root :: path @ [ name ]) in
        let self =
          {
            id = "api:" ^ full;
            package;
            library;
            path = full;
            kind = Module;
            signature = module_type_summary md.pmd_type.pmty_desc;
            doc = doc_text md.pmd_attributes;
            source = Source_ref.make ~path:file ~line:(line md.pmd_loc) ();
          }
        in
        let nested =
          match md.pmd_type.pmty_desc with
          | Pmty_signature nested -> signature_items ~functors ~package ~library ~root ~path:(path @ [ name ]) file nested
          | _ -> []
        in
        self :: nested
      (* [include module type of struct let cookie = Conn.cookie … end]: point-free aliases, each a public
         value of this module. Its signature names the target ([val cookie = Conn.cookie]); the snapshot
         later gives it the target's own signature and doc ({!alias_target}). *)
      | Psig_include { pincl_mod = { pmty_desc = Pmty_typeof { pmod_desc = Pmod_structure str; _ }; _ }; pincl_attributes; _ } ->
        List.concat_map
          (fun (si : structure_item) ->
            match si.pstr_desc with
            | Pstr_value (_, vbs) ->
              List.filter_map
                (fun (vb : value_binding) ->
                  match (vb.pvb_pat.ppat_desc, vb.pvb_expr.pexp_desc) with
                  | Ppat_var { txt = name; _ }, Pexp_ident { txt = target; _ } ->
                    let full = String.concat "." (root :: path @ [ name ]) in
                    Some
                      {
                        id = "api:" ^ full;
                        package;
                        library;
                        path = full;
                        kind = Value;
                        signature = Some (Printf.sprintf "val %s = %s" name (Format.asprintf "%a" Pprintast.longident target));
                        doc = (match doc_text vb.pvb_attributes with Some _ as d -> d | None -> doc_text pincl_attributes);
                        source = Source_ref.make ~path:file ~line:(line vb.pvb_loc) ();
                      }
                  | _ -> None)
                vbs
            | _ -> [])
          str
      (* [include module type of Driver.Make (Cdp_backend)]: the module IS that functor's result — index its
         items here, as members of this module, with the docs (and sources) of the functor's own
         signature. *)
      | Psig_include { pincl_mod = { pmty_desc = Pmty_typeof { pmod_desc = Pmod_apply ({ pmod_desc = Pmod_ident { txt = f; _ }; _ }, _); _ }; _ }; _ } -> (
        match functors (String.concat "." (Longident.flatten_exn f)) with
        | Some (ffile, result) -> signature_items ~functors ~package ~library ~root ~path ffile result
        | None -> [])
      (* [include Driver.PAGE], likewise; [include T] of this file's own is no other's to name *)
      | Psig_include { pincl_mod = { pmty_desc = Pmty_ident { txt = t; _ }; _ }; _ } -> (
        match functors (String.concat "." (Longident.flatten_exn t)) with
        | Some (tfile, result) -> signature_items ~functors ~package ~library ~root ~path tfile result
        | None -> [])
      | Psig_modtype mtd ->
        let full = String.concat "." (root :: path @ [ mtd.pmtd_name.txt ]) in
        [
          {
            id = "api:" ^ full;
            package;
            library;
            path = full;
            kind = Module_type;
            signature = Some "module type";
            doc = doc_text mtd.pmtd_attributes;
            source = Source_ref.make ~path:file ~line:(line mtd.pmtd_loc) ();
          };
        ]
      | _ -> [])
    (shown sg)

(* A file's leading floating doc — [(** … *)] then a blank line, so OCaml keeps it as [ocaml.text]
   instead of attaching it to the first item — documents the MODULE the file is. *)
let leading_doc (sg : signature) =
  match sg with
  | { psig_desc = Psig_attribute ({ attr_name = { txt = "ocaml.text"; _ }; _ } as a); _ } :: _ -> doc_text [ { a with attr_name = { a.attr_name with txt = "ocaml.doc" } } ]
  | _ -> None

let parse_interface ?(functors = no_functors) ~package ~library ~root ~file ~contents () =
  let lexbuf = Lexing.from_string contents in
  Lexing.set_filename lexbuf file;
  match Parse.interface lexbuf with
  | exception _ -> []
  | sg ->
    let self =
      match leading_doc sg with
      | Some doc when String.trim doc <> "" ->
        [ { id = "api:" ^ root; package; library; path = root; kind = Module; signature = Some "module : sig ...";
            doc = Some doc; source = Source_ref.make ~path:file ~line:1 () } ]
      | _ -> []
    in
    self @ (try signature_items ~functors ~package ~library ~root ~path:[] file sg with _ -> [])

let%test "a file's leading doc documents the module the file is" =
  let src = "(** Deterministic HTTP testing. *)\n\n(** A response. *)\ntype response\n" in
  match parse_interface ~package:"p" ~library:"l" ~root:"Hunt.Http" ~file:"http.mli" ~contents:src () with
  | m :: _ -> m.path = "Hunt.Http" && m.kind = Module && m.doc = Some "Deterministic HTTP testing."
  | [] -> false

let%test "a doc attached to the first item is that item's, not the module's" =
  let src = "(** A response. *)\ntype response\n" in
  not (List.exists (fun i -> i.path = "Hunt.Http") (parse_interface ~package:"p" ~library:"l" ~root:"Hunt.Http" ~file:"http.mli" ~contents:src ()))

let%test "extracts nested facade values" =
  let src = "module Paw : sig\n  module Basic_auth : sig\n    val make : unit -> int\n  end\nend\n" in
  match parse_interface ~package:"fennec" ~library:"fennec" ~root:"Fennec" ~file:"x.mli" ~contents:src () with
  | items -> List.exists (fun i -> i.path = "Fennec.Paw.Basic_auth.make") items

let root_module_of_file file =
  Filename.basename file |> Filename.remove_extension |> String.capitalize_ascii

(* [functor_results ~file ~contents] — the functors an interface declares, each by its in-library name
   ([driver.mli]'s [module Make (B : …) : sig … end] → ["Driver.Make"]) with its result signature, and the
   module types it declares (["Driver.PAGE"]) with theirs: both are what another interface includes *)
let functor_results ~file ~contents : (string * (string * signature)) list =
  let lexbuf = Lexing.from_string contents in
  Lexing.set_filename lexbuf file;
  match Parse.interface lexbuf with
  | exception _ -> []
  | sg ->
    let rec result = function
      | Pmty_functor (_, body) -> result body.pmty_desc
      | Pmty_signature res -> Some res
      | _ -> None
    in
    List.filter_map
      (fun (it : signature_item) ->
        match it.psig_desc with
        | Psig_module { pmd_name = { txt = Some name; _ }; pmd_type = { pmty_desc = Pmty_functor _ as f; _ }; _ } ->
          Option.map (fun res -> (root_module_of_file file ^ "." ^ name, (file, res))) (result f)
        | Psig_modtype { pmtd_name = { txt = name; _ }; pmtd_type = Some { pmty_desc = Pmty_signature res; _ }; _ } ->
          Some (root_module_of_file file ^ "." ^ name, (file, res))
        | _ -> None)
      sg

let%test "an include of a functor's result is that module's surface, documented by the functor" =
  let driver = "module Make (B : sig type t end) : sig\n  (** Click it. *)\n  val click : string -> unit\nend\n" in
  let fs = functor_results ~file:"hunt/driver.mli" ~contents:driver in
  let functors name = List.assoc_opt name fs in
  match parse_interface ~functors ~package:"p" ~library:"l" ~root:"Hunt.Live" ~file:"hunt/live.mli"
          ~contents:"include module type of Driver.Make (Cdp)\nval hydrated : int\n" () with
  | items ->
    List.exists (fun i -> i.path = "Hunt.Live.click" && i.doc = Some "Click it." && i.source.path = "hunt/driver.mli") items
    && List.exists (fun i -> i.path = "Hunt.Live.hydrated") items

let%test "so is an include of a module type another file declares" =
  let fs = functor_results ~file:"hunt/driver.mli" ~contents:"module type PAGE = sig\n  (** Click it. *)\n  val click : string -> unit\nend\n" in
  parse_interface ~functors:(fun name -> List.assoc_opt name fs) ~package:"p" ~library:"l" ~root:"Hunt.Browser" ~file:"hunt/browser.mli"
    ~contents:"include Driver.PAGE\n" ()
  |> List.exists (fun i -> i.path = "Hunt.Browser.click" && i.doc = Some "Click it.")

(** [alias_target item] — for a point-free alias item ([val cookie = Conn.cookie]), the path it names. *)
let alias_target (i : public_item) =
  match i.signature with
  | Some s when String.length s > 4 && String.sub s 0 4 = "val " -> (
    match String.index_opt s '=' with
    | Some k -> Some (String.trim (String.sub s (k + 1) (String.length s - k - 1)))
    | None -> None)
  | _ -> None

let%test "an include-of-struct alias is a public value naming its target" =
  let contents =
    "(** Reads. *)\ninclude module type of struct\n  let cookie = Conn.cookie\n  let param = Conn.param\nend\n"
  in
  match parse_interface ~package:"p" ~library:"l" ~root:"Paw" ~file:"paw.mli" ~contents () with
  | [ c; p ] ->
    c.path = "Paw.cookie" && alias_target c = Some "Conn.cookie" && p.path = "Paw.param" && c.doc = Some "Reads."
  | _ -> false

(** [module_aliases contents] — the modules an interface re-exports from elsewhere, each at its full
    nested path: [module Mail = Fennec_mail] and [module Handler : module type of Fennec_web.Handler]
    (inside [module Fur : sig … end] → ["Fur.Handler"]). A facade's items are its targets' items, under
    the name userland writes. *)
let module_aliases contents =
  match Parse.interface (Lexing.from_string contents) with
  | exception _ -> []
  | sg ->
    let name l = Format.asprintf "%a" Pprintast.longident l in
    let rec walk prefix sg =
      List.concat_map
        (fun item ->
          match item.psig_desc with
          | Psig_module { pmd_name = { txt = Some m; _ }; pmd_type; _ } -> (
            let path = prefix ^ m in
            match pmd_type.pmty_desc with
            | Pmty_alias l | Pmty_typeof { pmod_desc = Pmod_ident l; _ } -> [ (path, name l.txt) ]
            | Pmty_signature inner -> walk (path ^ ".") inner
            | _ -> [])
          | _ -> [])
        (shown sg)
    in
    walk "" sg

let%test "module aliases are read at their nested path, both alias forms" =
  module_aliases
    "module Mail = Fennec_mail\nmodule Accounts = Fennec_accounts.Accounts\nmodule Sift = Sift\n\
     module Fur : sig\n  include module type of struct include Fur end\n  module Handler : module type of Fennec_web.Handler\nend\n\
     module Tls : sig val x : int end\nmodule T : module type of struct include Y end"
  = [ ("Mail", "Fennec_mail"); ("Accounts", "Fennec_accounts.Accounts"); ("Sift", "Sift"); ("Fur.Handler", "Fennec_web.Handler") ]

let%test "what stands between two (**/**) is for the package itself, and no answer to anybody" =
  let src = "val a : int\n\n(**/**)\n\nval b : int\nmodule C : sig\n  val c : int\nend\nmodule D = Other\n\n(**/**)\n\nmodule E : sig\n  val e : int\n\n  (**/**)\n\n  val f : int\nend" in
  List.map (fun i -> i.path) (parse_interface ~package:"p" ~library:"l" ~root:"M" ~file:"m.mli" ~contents:src ()) = [ "M.a"; "M.E"; "M.E.e" ]
  && module_aliases src = []
