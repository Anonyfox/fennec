(* Applying — a seeker's note and CV for one live listing. The CV is checked like any upload from the open
   internet must be: an allowlist of kinds (PDF or plain text), checked three ways (the extension, the
   declared content type, and the bytes themselves — a PDF starts with "%PDF-", a text file holds no NULs
   and is UTF-8), and a size cap below the route's Body_limit (server.ml) so the seeker gets a sentence,
   not a bare 413. The bytes go to file storage in the app's own database — never the web root. *)

let max_cv = 2 * 1024 * 1024

(* the CVs' bucket opens at boot: [apply] writes to it inside its workflow's transaction *)
let () = Fennec_pulse_app.Files.declare "cvs"

type cv = { filename : string; content_type : string; data : string }

type kind = Pdf | Text

let lower = String.lowercase_ascii

let kind_of_name name =
  if Filename.check_suffix (lower name) ".pdf" then Some Pdf
  else if Filename.check_suffix (lower name) ".txt" then Some Text
  else None

(* the declared type, without parameters ("text/plain; charset=utf-8" → "text/plain") *)
let media_type ct = String.trim (lower (List.hd (String.split_on_char ';' ct)))

let looks_like kind data =
  match kind with
  | Pdf -> String.length data >= 5 && String.sub data 0 5 = "%PDF-"
  | Text -> (not (String.contains data '\000')) && String.is_valid_utf_8 data

(* the reason a CV is refused, in words a seeker can act on — or None *)
let check (cv : cv) =
  match kind_of_name cv.filename with
  | None -> Some "Your CV needs to be a PDF or a plain-text (.txt) file."
  | Some kind ->
    let declared = media_type cv.content_type in
    if String.length cv.data = 0 then Some "That file is empty."
    else if String.length cv.data > max_cv then Some "Your CV is over 2 MB — please send a smaller file."
    else if (kind = Pdf && declared <> "application/pdf") || (kind = Text && declared <> "text/plain") then
      Some "That file's type doesn't match its name — please send a PDF or a .txt file."
    else if not (looks_like kind cv.data) then Some "That file isn't really a PDF or text file."
    else None

(* a filename safe to store and to hand back in a Content-Disposition: the base name, no control chars *)
let clean_name name =
  let base = Filename.basename (String.map (function '\\' -> '/' | c -> c) name) in
  let b = String.map (fun c -> if Char.code c < 0x20 || c = '"' then '_' else c) base in
  if String.length b > 120 then String.sub b (String.length b - 120) 120 else b

exception Not_open
exception Already_applied
exception Bad_cv of string

type form = { uid : string; slug : string; name : string; email : string; note : string; cv : cv }

let[@workflow] apply (f : form) : Listing.t * Application.t =
  match Listing.find_one Listing.([%q slug = f.slug]) with
  | Some ({ status = Published; _ } as l) ->
    (match check f.cv with Some why -> raise (Bad_cv why) | None -> ());
    let uid = f.uid and lid = l.id in
    if Application.find_one Application.([%q listing = lid && applicant = uid]) <> None then raise Already_applied;
    let filename = clean_name f.cv.filename and content_type = media_type f.cv.content_type in
    let file = Fennec_pulse_app.Files.put ~bucket:"cvs" ~content_type ~filename f.cv.data in
    let a =
      Application.create
        { id = ""; listing = l.id; org = l.org; applicant = f.uid; name = f.name; email = f.email; note = f.note;
          cv = file; cv_name = filename; cv_type = content_type; cv_size = String.length f.cv.data;
          applied_at = Fennec_pulse_app.Schedule.now () }
    in
    (l, a)
  | _ -> raise Not_open

let[@after apply] tell_employer ((l : Listing.t), (a : Application.t)) = Mails.application_received l a

(* the CV back — only for the owner of the listing's org; anyone else gets None (a 404, not a 403: an
   application's existence is nobody else's business) *)
let cv_for ~uid id =
  match Application.find_one Application.([%q id = id]) with
  | Some a when Access.owns uid a.org -> Option.map (fun (_, bytes) -> (a, bytes)) (Fennec_pulse_app.Files.get ~bucket:"cvs" a.cv)
  | _ -> None

let cv ?(content_type = "application/pdf") filename data = { filename; content_type; data }

let%test "a real PDF or UTF-8 text passes" =
  check (cv "Rumi CV.PDF" "%PDF-1.7\n…") = None
  && check (cv ~content_type:"text/plain; charset=utf-8" "cv.txt" "Rumi — den keeper, 6 seasons") = None

let%test "the allowlist: wrong extension, mismatched type, or lying bytes are refused" =
  check (cv "cv.docx" "PK\003\004") <> None
  && check (cv ~content_type:"text/html" "cv.txt" "<script>") <> None
  && check (cv "cv.pdf" "MZ\144\000 not a pdf") <> None
  && check (cv ~content_type:"text/plain" "cv.txt" "bin\000ary") <> None
  && check (cv ~content_type:"text/plain" "cv.txt" "\xff\xfe broken utf8") <> None
  && check (cv "cv.pdf" "") <> None

let%test "the size cap is a sentence, not a crash" =
  check (cv "big.pdf" ("%PDF-" ^ String.make max_cv 'x')) = Some "Your CV is over 2 MB — please send a smaller file."

let%test "stored names are base names with no header-breaking characters" =
  clean_name "C:\\Users\\rumi\\cv\"; x.pdf" = "cv_; x.pdf" && clean_name "../../etc/passwd" = "passwd"
  && clean_name "a\r\nb.txt" = "a__b.txt"
