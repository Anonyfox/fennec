(* What livereload does in a page: a script that keeps a websocket open. The command watches what is built, and the server passes on what it says.

   - A page knows the state of the app that it shows: the server that has rendered it wrote its name into this script. A server that greets with another one makes
     it load again. That a connection breaks means nothing: `fennec dev` starts the server after each change, and a laptop sleeps.
   - "css" gets the stylesheets again.
   - "patch {from, to, …}" is what a page that shows [from] has to do to show [to]. Its script runs the modules that have changed once more, and what was the old one's
     becomes the new one's, so whoever holds it has the new parts. Then the page is drawn anew. Whatever does not fit, or fails, loads it again.
   - Anything else loads it again.

   The script is put into the answer and into no file, and in production there is none. *)

let endpoint = "/_fennec/livereload"

(* A dropped socket is opened again at once: `fennec dev` holds the port meanwhile, so the connection waits for the next server. When that fails, a short and even wait follows, spread
   a little so that ten tabs do not come at the same moment. A hidden tab waits until it is looked at; its socket may be dead without a word then, so it is always a new one. *)
let client_script ~state =
  Printf.sprintf
    {js|(function(){
  var url = (location.protocol === "https:" ? "wss://" : "ws://") + location.host + %S;
  var state = %S, retry = 250, socket = null, live = false, pending = null;
  function sheets(){
    document.querySelectorAll('link[rel="stylesheet"]').forEach(function(link){
      var url = new URL(link.href);
      url.searchParams.set("_fennec", Date.now());
      link.href = url.href;
    });
  }
  function run(texts){
    var modules = jsoo_runtime.caml_get_global_data();
    texts.forEach(function(text){
      var name = /^\/\/# shape: ([^:]+):/.exec(text)[1], old = modules[name];
      (0, eval)(text);
      var made = modules[name];
      if (old && old !== made) {
        old.length = 0;
        for (var i = 0; i < made.length; i++) old[i] = made[i];
        modules[name] = old;
      }
    });
  }
  function patch(news){
    if (news.from !== state) return news.to === state || location.reload();
    var script = document.querySelector('script[src^="/_apps/"][src$="/main.js"]');
    /* what only the server draws, it has to draw */
    if (!script || !window.__fur_hydrated) return location.reload();
    var texts = news.scripts[script.getAttribute("src").split("/")[2]];
    if (texts === null) return location.reload();
    try {
      if (news.styles !== null) document.querySelectorAll("style").forEach(function(style){
        if (style.textContent.indexOf("[data-fur=") >= 0) style.textContent = news.styles;
      });
      if (news.sheets) sheets();
      if (texts) {
        var x = scrollX, y = scrollY;
        /* the data that the page came with is from before */
        window.__FUR_DATA__ = undefined;
        run(texts);
        scrollTo(x, y);
      }
      state = news.to;
      dispatchEvent(new CustomEvent("fennec:patched"));
    } catch (why) { console.warn("[fennec] the page is loaded again:", why); location.reload(); }
  }
  function schedule(){
    if (pending !== null || live || document.hidden) return;
    pending = setTimeout(connect, retry + Math.floor(Math.random() * retry));
  }
  function anew(){
    if (pending !== null) { clearTimeout(pending); pending = null; }
    if (socket) { socket.onclose = socket.onmessage = null; try { socket.close(); } catch(_){} socket = null; }
    live = false;
    connect();
  }
  function connect(){
    pending = null;
    try { socket = new WebSocket(url); } catch(_) { socket = null; return schedule(); }
    socket.onopen = function(){ live = true; };
    socket.onmessage = function(event){
      var said = event.data;
      if (typeof said !== "string") return;
      if (said.slice(0, 5) === "boot:") { if (said.slice(5) !== state) location.reload(); }
      else if (said.slice(0, 6) === "patch ") patch(JSON.parse(said.slice(6)));
      else if (said === "css") sheets();
      else location.reload();
    };
    socket.onclose = function(){
      var dropped = live; live = false; socket = null;
      if (dropped && !document.hidden && pending === null) pending = setTimeout(connect, 0);
      else schedule();
    };
    socket.onerror = function(){ try { socket.close(); } catch(_){} };
  }
  addEventListener("visibilitychange", function(){ if (!document.hidden) anew(); });
  addEventListener("focus", anew);
  /* one that is opened while the page still loads is broken off, and the console says so each time */
  if (document.readyState === "complete") connect();
  else addEventListener("load", connect, { once: true });
})();|js}
    endpoint state

let script_tag ~state = Printf.sprintf "<script>%s</script>" (client_script ~state)

(* Last index of [needle] in [hay], case-insensitive, Stdlib only. Allocation-free: compares
   char-by-char rather than [String.sub]'ing a fresh substring at every position (which, on a
   page with no match, would allocate O(n) garbage). Case-insensitive so a legal "</BODY>" or
   "</Body>" is still found. *)
let rfind_ci hay needle =
  let nh = String.length hay and nn = String.length needle in
  if nn = 0 || nn > nh then None
  else
    let matches i =
      let rec go k = k >= nn || (Char.lowercase_ascii hay.[i + k] = Char.lowercase_ascii needle.[k] && go (k + 1)) in
      go 0
    in
    let rec scan i = if i < 0 then None else if matches i then Some i else scan (i - 1) in
    scan (nh - nn)

(* rfind_ci *)
let%test "rfind_ci: finds </body>"        = rfind_ci "<html><body>hi</body></html>" "</body>" = Some 14

let%test "rfind_ci: case-insensitive"     = rfind_ci "<BODY>hi</BODY>" "</body>" <> None
let%test "rfind_ci: mixed case"           = rfind_ci "<Body>hi</Body>" "</body>" <> None
let%test "rfind_ci: not found"            = rfind_ci "<html><p>hi</p></html>" "</body>" = None
let%test "rfind_ci: empty needle"         = rfind_ci "abc" "" = None
let%test "rfind_ci: needle longer"        = rfind_ci "ab" "abcdef" = None

let%test "rfind_ci: finds LAST occurrence" =
  rfind_ci "<body></body><body></body>" "</body>" = Some 19

(* Insert the livereload script before the last </body> (or append if absent). In-memory only —
   the response body the server already produced, lightly transformed; spliced into the ORIGINAL
   body so its casing is preserved. *)
let inject_html ~state (body : string) : string =
  let script_tag = script_tag ~state in
  match rfind_ci body "</body>" with
  | Some i -> String.sub body 0 i ^ script_tag ^ String.sub body i (String.length body - i)
  | None -> body ^ script_tag

(* inject_html *)
let%test "inject: before </body>" =
  let r = inject_html ~state:"1" "<html><body>hi</body></html>" in
  Hunt_unit.contains r "<script>" && Hunt_unit.contains r "</body>"

let%test "inject: no </body> appends" =
  let r = inject_html ~state:"1" "<html><body>hi" in
  let len = String.length r in
  len > String.length "<html><body>hi" && String.sub r (len - String.length "</script>") (String.length "</script>") = "</script>"

let%test "inject: preserves original content" =
  let r = inject_html ~state:"1" "<html><body>content</body></html>" in
  Hunt_unit.contains r "content"

let%test "inject: endpoint in output" =
  let r = inject_html ~state:"1" "<html><body></body></html>" in
  Hunt_unit.contains r endpoint

let%test "inject: empty body" =
  let r = inject_html ~state:"1" "" in
  Hunt_unit.contains r "<script>"
