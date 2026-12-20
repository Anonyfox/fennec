(* One import of a spreadsheet: the file as uploaded (kept, so the preview and the confirm judge the SAME
   bytes and the batch page can show what came in), who brought it, and where it stands:

     draft    uploaded and previewed — nothing written yet
     applied  its rows are in the book, every den stamped with this batch's id
     undone   taken back out: the dens it stamped (and everything on them) are gone

   Server-only — the import pages are server-rendered, so a batch is never published. *)

type status = Draft | Applied | Undone [@@deriving model]

type t = {
  id : string;
  by : string;
  by_handle : string;
  filename : string;
  csv : string;
  status : status;
  dens : int;
  foxes : int;
  at : float;
  settled_at : float;
}
[@@deriving collection ~name:"import_batches"]

let () = [%index status; at]

let status_label = function Draft -> "Not confirmed" | Applied -> "Imported" | Undone -> "Undone"
