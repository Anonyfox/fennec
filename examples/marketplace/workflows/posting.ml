(* Posting a listing — the supply side's one form, as two workflows (create, update) over the same draft
   shape. The anti-spam floor lives here, where no route can skip it:

   - a NEW listing is never published directly: it is a draft, or (submitted) pending review. Auto-approve
     for trusted employers is a policy this example deliberately does NOT ship — an open-submission board
     that lets a fresh account publish is a spam board within a week; trust is earned by a moderator.
   - a per-account posting limit: at most [daily_limit] new listings per account per 24 hours, counted
     from the data itself (so it holds across restarts and replicas).
   - the form's honeypot field is checked by the handler before it ever calls in here. *)

type draft = {
  title : string;
  summary : string;
  description : string;
  region : Listing.region;
  den_type : Listing.den_type;
  remote : bool;
  salary_min : int;
  salary_max : int;
}

exception Too_many_today
exception No_org
exception Not_editable

let daily_limit = 5

(* the URL of a listing: its title, made URL-safe, plus a short random tail (titles repeat) *)
let slugify title =
  let b = Buffer.create (String.length title) in
  String.iter
    (fun c ->
      match Char.lowercase_ascii c with
      | ('a' .. 'z' | '0' .. '9') as c -> Buffer.add_char b c
      | _ -> if Buffer.length b > 0 && Buffer.nth b (Buffer.length b - 1) <> '-' then Buffer.add_char b '-')
    title;
  let s = Buffer.contents b in
  let s = if String.length s > 0 && s.[String.length s - 1] = '-' then String.sub s 0 (String.length s - 1) else s in
  let s = if String.length s > 48 then String.sub s 0 48 else s in
  (if s = "" then "den" else s) ^ "-" ^ String.lowercase_ascii (Fennec_pulse_app.Random.id ~n:5 ())

let posted_today uid ~now =
  let since = now -. Fur.Time.days 1 in
  Listing.count Listing.([%q posted_by = uid && created_at > since])

let audit uid status ~now = { Listing.Event.status; by = uid; who = Access.label_of uid; at = now; note = "" }

let[@workflow] create ((uid : string), (d : draft), (submit : bool)) : Listing.t =
  let org = match Access.org_of uid with Some o -> o | None -> raise No_org in
  let now = Fennec_pulse_app.Schedule.now () in
  if posted_today uid ~now >= daily_limit then raise Too_many_today;
  let status = if submit then Listing.Pending else Listing.Draft in
  Listing.create
    { id = ""; slug = slugify d.title; org = org.id; org_name = org.name; title = d.title; summary = d.summary;
      description = d.description; region = d.region; den_type = d.den_type; remote = d.remote;
      salary_min = d.salary_min; salary_max = d.salary_max; status; reason = ""; posted_by = uid;
      created_at = now; published_at = 0.; renew_mailed = false;
      history = (Listing.Draft :: (if submit then [ Listing.Pending ] else [])) |> List.map (fun s -> audit uid s ~now) }

(* edit the text of a draft or a sent-back listing; [submit] also sends it (back) to review *)
let[@workflow] update ((uid : string), (id : string), (d : draft), (submit : bool)) : Listing.t =
  match Listing.find_one Listing.([%q id = id]) with
  | Some l when Access.owns uid l.org ->
    if not (Listing.editable l) then raise Not_editable;
    let l =
      Listing.save
        { l with title = d.title; summary = d.summary; description = d.description; region = d.region;
          den_type = d.den_type; remote = d.remote; salary_min = d.salary_min; salary_max = d.salary_max }
    in
    if submit then Transitions.move (Transitions.User uid, l.id, Transitions.Submit, "") else l
  | _ -> Fennec.not_found () (* none — or another employer's, which is the same thing to [uid] *)

let%test "slugs are URL-safe, bounded, and never collide on a repeated title" =
  let a = slugify "Night Watch — Oasis Gate!" and b = slugify "Night Watch — Oasis Gate!" in
  String.length a > 18 && String.sub a 0 17 = "night-watch-oasis" && a <> b
  && String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-') a
  && String.sub (slugify "¡¡!!") 0 4 = "den-"
