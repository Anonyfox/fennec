open Discover_model

(* Golden task fixtures. These assert SOURCE-TRUTH, not prose: for a task-shaped query, discover must
   return the right CARD type, recommend APIs in the right framework AREA, and back them with the right
   evidence FILES. They deliberately do NOT pin an exact winning symbol or hand-written summary words —
   the ranker is generic (no per-task table), so golden checks the area it lands in, which stays stable
   as the framework evolves. Substrings match against the rendered API paths / evidence source paths. *)
type expected = {
  query : string;
  card : string;  (** "plan" or "compare" *)
  uses_include : string list;  (** each must be a substring of some recommended API path *)
  evidence_include : string list;  (** each must be a substring of some evidence source path *)
}

let tasks =
  [
    { query = "protect only matched admin routes with basic auth"; card = "plan";
      uses_include = [ "Basic_auth"; "use_matched" ]; evidence_include = [ "server.ml"; "domains_test" ] };
    { query = "set and delete a response cookie"; card = "plan";
      uses_include = [ "set_cookie"; "delete_cookie" ]; evidence_include = [ "examples/" ] };
    { query = "add signed cookie-backed sessions"; card = "plan";
      uses_include = [ "Session" ]; evidence_include = [ "examples/" ] };
    { query = "build an SSR page with a local counter"; card = "plan";
      uses_include = [ "Fur" ]; evidence_include = [ "counter.mlx" ] };
    { query = "write an HTTP test"; card = "plan";
      uses_include = [ "Hunt.Http" ]; evidence_include = [ "test/http" ] };
    { query = "upload a file from a multipart form"; card = "plan";
      uses_include = [ "Multipart"; "Paw.file" ]; evidence_include = [ "apply/slug_.mlx" ] };
    { query = "stream a response body in chunks"; card = "plan";
      uses_include = [ "Conn.send_chunked" ]; evidence_include = [ "examples/site" ] };
    { query = "add a dynamic route and typed path link"; card = "plan";
      uses_include = [ "Fur.Router" ]; evidence_include = [ "id_.mlx" ] };
    (* tool tasks are answered by the `fennec` command that does them, read off the CLI's own source *)
    { query = "resize an image"; card = "plan"; uses_include = [ "fennec image" ]; evidence_include = [ "cli/fennec.ml" ] };
    { query = "create a new app"; card = "plan"; uses_include = [ "fennec new" ]; evidence_include = [ "cli/fennec.ml" ] };
    { query = "deploy to production"; card = "plan"; uses_include = [ "fennec release" ]; evidence_include = [ "cli/fennec.ml" ] };
    { query = "reset the dev database"; card = "plan"; uses_include = [ "fennec clean" ]; evidence_include = [ "cli/fennec.ml" ] };
    (* syntax tasks are answered by the ppx surface that does them (read off the doc each ppx gives it),
       backed by an example app that writes it *)
    { query = "schedule a nightly job"; card = "plan"; uses_include = [ "let[@cron]" ]; evidence_include = [ "examples/"; "workflows/" ] };
    { query = "run code after an order is placed"; card = "plan"; uses_include = [ "let[@after]" ]; evidence_include = [ "examples/"; "workflows/" ] };
    { query = "query documents by field"; card = "plan"; uses_include = [ "[%q]" ]; evidence_include = [ "examples/" ] };
    { query = "add an index"; card = "plan"; uses_include = [ "[%index]" ]; evidence_include = [ "examples/" ] };
    { query = "make a database collection"; card = "plan"; uses_include = [ "[@@deriving collection]" ]; evidence_include = [ "examples/" ] };
    { query = "validate an email field"; card = "plan"; uses_include = [ "[@email]" ]; evidence_include = [ "examples/" ] };
    (* the verb picks the surface: a test is written as syntax, the suite is run as a command *)
    { query = "write a unit test"; card = "plan"; uses_include = [ "let%test" ]; evidence_include = [ "examples/" ] };
    { query = "write a browser test"; card = "plan"; uses_include = [ "let%browser" ]; evidence_include = [ "test/browser" ] };
    { query = "run the browser tests"; card = "plan"; uses_include = [ "fennec test" ]; evidence_include = [ "cli/fennec.ml" ] };
    { query = "choose Pulse live data vs local Fur state"; card = "compare";
      (* the local side is proven by a component of an example, not by the inside of the framework *)
      uses_include = [ "Fur.signal"; "let query" ];
      evidence_include = [ "examples/site/web/components/counter.mlx" ] };
  ]

let card_name = function
  | Plan _ -> "plan"
  | Compare _ -> "compare"
  | Browse _ -> "browse"
  | Why _ -> "why"
  | Insufficient _ -> "insufficient"

let card_uses = function
  | Plan { uses; _ } -> List.map (fun i -> i.path) uses
  | Compare { left; right; _ } -> [ left.path; right.path ]
  | Browse { items; _ } -> List.map (fun i -> i.path) items
  | _ -> []

let card_evidence = function
  | Plan { evidence; _ } | Compare { evidence; _ } | Browse { evidence; _ } ->
    List.map (fun (e : evidence) -> e.source.path) evidence
  | _ -> []

(* a card is "bounded" — the orientation contract is one screen, not a match dump *)
let card_lines card = 1 + List.length (String.split_on_char '\n' (Render_text.render card))

let contains ~needle haystack =
  let needle = String.lowercase_ascii needle and haystack = String.lowercase_ascii haystack in
  let n = String.length needle and h = String.length haystack in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let all_in ~needles haystack = List.for_all (fun needle -> contains ~needle haystack) needles

(* every [parts]-th entry from the [part]-th on: a suite in parts is shared among processes *)
let share (part, parts) l = List.filteri (fun k _ -> k mod parts = part) l

let check ?(part = (0, 1)) snapshot =
  List.filter_map
    (fun t ->
      (* card type is judged on the DEFAULT card the user sees; presence of APIs/evidence on the --more
         card (a superset) so a tight default screen never fails a legitimately-present item *)
      let default_card = Query.query snapshot ~more:false t.query in
      let more_card = Query.query snapshot ~more:true t.query in
      let uses = String.concat " " (card_uses more_card) in
      let evidence = String.concat " " (card_evidence more_card) in
      let card_ok = card_name default_card = t.card && card_name more_card = t.card in
      let uses_ok = all_in ~needles:t.uses_include uses in
      let evidence_ok = all_in ~needles:t.evidence_include evidence in
      let bounded_ok = card_lines default_card <= 48 in
      if card_ok && uses_ok && evidence_ok && bounded_ok then None
      else
        Some
          (Printf.sprintf
             "%S expected %s/uses⊇[%s]/evidence⊇[%s]; got %s/uses [%s]/evidence [%s]%s"
             t.query t.card
             (String.concat ", " t.uses_include)
             (String.concat ", " t.evidence_include)
             (card_name default_card) uses evidence
             (if bounded_ok then "" else Printf.sprintf "/UNBOUNDED %d lines" (card_lines default_card))))
    (share part tasks)

(* The ANSWER suite: everyday tasks, phrased the way people ask, each with the APIs / syntax / commands
   any of which is the right answer. The contract is the card's headline — the first use, what
   "Reach for …" names. Broader than {!tasks}: gated by its own inline test in discover.ml and by
   [fennec test docs --discover]. *)
let answers =
  [
    ("schedule a nightly job", [ "let[@cron]" ]);
    ("run code after an order is placed", [ "let[@after]" ]);
    ("query documents by field", [ "[%q]" ]);
    ("add an index", [ "[%index]" ]);
    ("send a confirmation email after checkout", [ "Mail.send"; "let[@after]"; "let subject" ]);
    ("write an html email template", [ "let subject" ]);
    ("read a prompt from a file on the server", [ "Fennec.Private.file" ]);
    ("show markdown articles from a folder", [ "Fennec.Private.folder" ]);
    ("validate an email field", [ "[@email]" ]);
    ("write a unit test", [ "let%test" ]);
    ("run a job every minute", [ "let[@every]" ]);
    ("make a database collection", [ "[@@deriving collection]" ]);
    ("update a field of a document", [ "[%set]" ]);
    ("scope css to a component", [ "[%%style]" ]);
    ("optimistic ui update for a method", [ "let optimistic" ]);
    ("only signed in users may call a method", [ "let call"; "let access" ]);
    ("start the dev server", [ "fennec dev" ]);
    ("build an SSR page with a local counter", [ "Fur.signal" ]);
    ("local counter", [ "Fur.signal" ]);
    ("local Fur state", [ "Fur.signal" ]);
    ("write a browser test", [ "let%browser"; "Hunt.Browser" ]);
    ("run the browser tests", [ "fennec test" ]);
    ("resize an image", [ "fennec image" ]);
    ("set a cookie", [ "Paw.set_cookie"; "Conn.set_cookie" ]);
    ("read a cookie", [ "Paw.cookie"; "Conn.cookie" ]);
    ("write an HTTP test", [ "let%http"; "Hunt.Http" ]);
    ("create a new app", [ "fennec new" ]);
    ("sort results by date", [ "[%sort]" ]);
    ("send an email", [ "Mail.send"; "let subject" ]);
    ("send a password reset email", [ "send_reset_password_email" ]);
    ("validate a form", [ "Sift.validate"; "Fur.Form" ]);
    ("log a user in", [ "login_with_password"; "Accounts.sign_in" ]);
    ("log out", [ "Accounts.logout"; "Accounts.sign_out" ]);
    ("encode a record as json", [ "encode_json" ]);
    ("basic auth", [ "Paw.Basic_auth" ]);
    ("rate limit requests", [ "Paw.Rate_limit" ]);
    ("serve static files", [ "Paw.Static" ]);
    ("websocket", [ "Paw.Websocket"; "Paw.Ws" ]);
    ("server sent events", [ "Paw.sse"; "Paw.Sse" ]);
    ("upload a file", [ "Paw.file"; "Conn.file"; "Paw.Multipart"; "Pulse.Files" ]);
    ("publish live data", [ "let query" ]);
    ("subscribe to live data", [ "let query" ]);
    ("call a method from the client", [ "let call" ]);
    ("define a method", [ "let call" ]);
    (* in a page with a form or a button it is that one, which can also say something on the next page *)
    ("redirect", [ "Paw.redirect"; "Conn.redirect"; "Fennec.Fur.Form.redirect" ]);
    ("json response", [ "Paw.json" ]);
    ("add a route", [ "Paw.get"; "Paw.Route"; "Paw.route" ]);
    ("middleware", [ "Paw.use" ]);
    ("deploy to production", [ "fennec release" ]);
    ("reset the dev database", [ "fennec clean" ]);
    ("open a REPL", [ "fennec console" ]);
    ("list all routes and who may open them", [ "fennec routes" ]);
    ("add a second app", [ "Fennec.endpoint" ]);
    ("set up https", [ "Fennec.Acme"; "Fennec.Tls"; "Paw.Acme"; "Paw.Force_https" ]);
    ("csrf protection", [ "Fennec.endpoint"; "Paw.Csrf" ]);
    ("cors", [ "Paw.Cors" ]);
    ("session", [ "Paw.Session" ]);
    ("current user", [ "Accounts.user_id"; "Accounts.current_user"; "Accounts.user"; "Pulse.user_id" ]);
    ("create a user", [ "Accounts.create_user" ]);
    ("transaction", [ "Pulse.transaction"; "let[@workflow]" ]);
    ("make a function atomic", [ "let[@workflow]" ]);
    ("get a url query parameter", [ "query_params"; "Paw.query"; "Conn.query"; "Fur.query" ]);
    ("read a path parameter", [ "path_param"; "Paw.param"; "Conn.param" ]);
    ("return a 404", [ "not_found" ]);
    ("set a response header", [ "set_header"; "Paw.Set_header" ]);
    ("send html", [ "Paw.html" ]);
    ("stream a large file", [ "Paw.send_file"; "Conn.stream"; "Conn.send_file" ]);
    ("delete a cookie", [ "delete_cookie" ]);
    ("add cors headers", [ "Paw.Cors" ]);
    ("protect a form against csrf", [ "Paw.Csrf" ]);
    ("limit request body size", [ "Paw.Body_limit" ]);
    ("log every request", [ "Paw.Logger" ]);
    ("add a correlation id", [ "Paw.Request_id" ]);
    ("render a component to html", [ "Fur.to_html" ]);
    ("toggle a boolean in a component", [ "Fur.signal" ]);
    ("run code when a component mounts", [ "Fur.on_mount" ]);
    ("set the page title", [ "Fur.Head" ]);
    ("find one document by id", [ "Pulse.get"; "[%q]" ]);
    ("delete documents", [ "Pulse.delete"; "Pulse.remove" ]);
    ("insert a document", [ "Pulse.insert"; "Pulse.create" ]);
    ("subscribe to a publication in a component", [ "let query" ]);
    ("restrict a publication to the current user", [ "let visible" ]);
    ("send a welcome email when a user signs up", [ "on_create_user"; "Mail.send"; "let[@after]"; "Fennec.Mail"; "let subject" ]);
    ("hash a password", [ "Accounts.Password"; "password_hasher" ]);
    ("require login for a page", [ "let access"; "Who.signed_in" ]);
    ("retry a failing job", [ "let[@cron]"; "let[@every]"; "Mail.send"; "let[@after]" ]);
    ("redirect after login", [ "Accounts.sign_in"; "Paw.redirect" ]);
    ("show a form validation error", [ "Fur.Form"; "Sift.validate"; "Sift.error" ]);
    ("paginate a list of documents", [ "Pulse.find"; "let query" ]);
    ("cache a response", [ "Paw.Cache_control"; "Paw.Etag" ]);
    ("compress responses", [ "Paw.serve" ]);
    ("add a health check endpoint", [ "Paw.Health" ]);
    ("serve a favicon", [ "fennec image" ]);
    ("set a session value", [ "Paw.Session" ]);
    ("read the current user in a method", [ "Fennec.Accounts.me"; "Fennec.Accounts.current_user" ]);
    ("deny a method call", [ "let call"; "let access"; "Fennec.forbidden" ]);
    ("reject invalid input with a message", [ "Fennec.invalid"; "Pulse.invalid"; "Fur.Invalid" ]);
    ("throw a validation error from a workflow", [ "Fennec.invalid"; "Fur.Invalid" ]);
    ("send json from a handler", [ "Paw.json" ]);
    ("run a background job", [ "let[@every]"; "let[@cron]"; "Pulse.Schedule" ]);
    ("keep a worker running forever", [ "let[@always]" ]);
    ("schedule a job for later", [ "let[@cron]"; "Pulse.Schedule"; "let[@every]" ]);
    ("test a component", [ "let%test" ]);
    ("seed the database in dev", [ "let seed" ]);
    ("change the shape of stored documents", [ "let%migration"; "Fennec.Migration" ]);
    ("rename a field of existing documents", [ "let%migration"; "Fennec.Migration" ]);
    ("read an environment variable", [ "Fennec.setting"; "Fennec.secret" ]);
    ("where do I put an api key", [ "Fennec.secret" ]);
    ("open a websocket", [ "Paw.Websocket"; "Paw.Ws" ]);
    ("generate an id", [ "Pulse.Random" ]);
    ("render a list of items in a component", [ "Fur.each" ]);
    ("handle a form submit in a component", [ "onSubmit"; "Fur.Form"; "let call"; "Fur.on" ]);
    ("add a click handler", [ "onClick"; "Fur.on" ]);
    ("show a loading state while a method runs", [ "let call" ]);
    ("store data in the browser", [ "Fur.Browser" ]);
    ("format a timestamp as a date", [ "Fur.Time"; "Fur.Time.date" ]);
    ("show how long ago something happened", [ "Fur.Time"; "Fur.Time.ago" ]);
    ("build a link with query parameters", [ "Fur.Url"; "Fur.Url.with_query" ]);
    ("navigate to another page from code", [ "Fur.navigate"; "Fur.Router" ]);
    ("read a request header", [ "req_header" ]);
    ("set the response status code", [ "set_status" ]);
    ("gracefully shut down the server", [ "Fennec.serve" ]);
    ("serve multiple domains", [ "Fennec.serve"; "Paw.endpoint"; "Host_router" ]);
    ("enforce https redirects", [ "Paw.Force_https" ]);
    ("add security headers", [ "Paw.Security_headers" ]);
    ("assign a role to a user", [ "set_roles"; "grant_role" ]);
    ("check if a user has a role", [ "has_role"; "Accounts.can" ]);
    ("verify a user's email address", [ "send_verification_email"; "verify_email" ]);
    ("enable two factor authentication", [ "enroll_totp"; "mfa" ]);
    ("remove a document by id", [ "Pulse.delete"; "Pulse.remove" ]);
    ("count documents in a collection", [ "Pulse.count" ]);
    ("update many documents at once", [ "Pulse.update"; "[%set]" ]);
    ("watch a collection for changes", [ "let query"; "Pulse.Collection" ]);
    ("send a magic link login email", [ "email_login_link"; "magic_link" ]);
    ("reset a forgotten password", [ "send_reset_password_email"; "password_reset" ]);
    ("change a user's password", [ "change_password"; "set_password" ]);
    ("log in with google", [ "Oidc.google"; "OAuth" ]);
    ("upload an image and resize it", [ "fennec image"; "Paw.file" ]);
    ("show a flash message after a redirect", [ "Fur.flash"; "Handler.redirect"; "Form.redirect" ]);
    ("redirect with a flash message", [ "Form.redirect"; "Handler.redirect" ]);
    ("define a typed form", [ "Fur.Form"; "[@@deriving model]" ]);
    ("run a function on the server only", [ "Server_only"; "server" ]);
    ("hydrate a component in the browser", [ "Fur.Island" ]);
    ("make a page static with no javascript", [ "static" ]);
    ("add a stylesheet", [ "[%%style]" ]);
    ("format a date", [ "Http_date" ]);
    ("parse a json body", [ "Action.json"; "decode_json" ]);
    ("validate a number range", [ "[@min]"; "[@max]" ]);
    ("make a field optional", [ "[@@deriving model]" ]);
    ("rename a field in the database", [ "[@key]" ]);
    ("lazy load data in a component", [ "Fur.Data" ]);
    ("run code periodically on the client", [ "Fur.interval"; "every"; "setInterval"; "Platform" ]);
    ("throttle login attempts", [ "Accounts.sign_in"; "Accounts.make"; "login_with_password" ]);
    ("audit who changed what", [ "Accounts.Audit" ]);
    ("store a file upload", [ "Pulse.Files" ]);
    ("accept a file upload", [ "Paw.file"; "Conn.file"; "Pulse.Files" ]);
    ("serve a stored file for download", [ "Paw.download"; "Conn.download" ]);
    ("restrict a route to a role", [ "require_role" ]);
    ("add a sitemap for search engines", [ "Sitemap" ]);
    ("declare an RBAC policy", [ "Roles.policy"; "rbac" ]);
    ("optimistic method with client simulation", [ "let optimistic" ]);
    ("upload a file in a browser test", [ "upload" ]);
    ("test a cron job at a given time", [ "run_due"; "Schedule.now" ]);
    ("store a file from inside a workflow", [ "Pulse.Files" ]);
    ("read a url query parameter in a form handler's view", [ "Fur.query" ]);
    ("invite a member to an organization by email", [ "issue_org_invite" ]);
    ("list the members of an organization", [ "org_members" ]);
    ("sign a user in right after signup", [ "login_new_user" ]);
    ("drag and drop a card between columns", [ "set_drag_data"; "drag_data"; "onDrop" ]);
    ("read the audit log", [ "audit_log"; "Audit" ]);
    ("upsert a document by its id", [ "Pulse.save"; "Pulse.upsert" ]);
    ("my own error message when a field is empty", [ "non_empty" ]);
    ("run one expression against the app from a script", [ "eval"; "console" ]);
    (* a test-caliber task headlines its frame (the suite registration), the step is the card's next use *)
    ("fire a cron job by hand in a system test", [ "Hunt.System"; "let%system"; "run_due" ]);
    ("drag an element onto another in a browser test", [ "let%browser"; "Hunt.Browser"; "Browser.drag" ]);
    ("press a key on a focused element in a browser test", [ "let%browser"; "Browser.press" ]);
    (* a form that posts has it by itself, so what is left to add is the paw *)
    ("add a csrf token to a form in a component", [ "Fennec.Fur.Form"; "Paw.Csrf"; "csrf_field"; "Fur.Csrf" ]);
    ("parse an uploaded CSV", [ "Csv" ]);
    ("export rows as a CSV file", [ "Csv.to_string"; "Csv" ]);
    ("keyboard shortcut for the page", [ "on_key" ]);
    ("focus an input from code", [ "Browser.focus" ]);
    ("ctrl enter submits a textarea", [ "chord" ]);
    ("highlight the active nav link", [ "pathname" ]);
    ("read the url path in a component", [ "pathname" ]);
    ("draw an svg chart in a component", [ "Fur.num" ]);
    ("per-request singleton state for a library", [ "Per_render" ]);
    ("paginate a query with skip and limit", [ "Pulse.find" ]);
    ("a form that only uploads a file", [ "Form.read"; "Fennec.Fur.Form" ]);
  ]

let check_answers ?(part = (0, 1)) snapshot =
  List.filter_map
    (fun (query, any_of) ->
      match card_uses (Query.query snapshot ~more:false query) with
      | headline :: _ when List.exists (fun needle -> contains ~needle headline) any_of -> None
      | shown ->
        Some (Printf.sprintf "%S expected the headline to be one of [%s]; got [%s]" query (String.concat ", " any_of) (String.concat ", " shown)))
    (share part answers)
