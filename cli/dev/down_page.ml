let escaped text =
  let out = Buffer.create (String.length text) in
  String.iter (function '<' -> Buffer.add_string out "&lt;" | '>' -> Buffer.add_string out "&gt;" | '&' -> Buffer.add_string out "&amp;" | c -> Buffer.add_char out c) text;
  Buffer.contents out

let page ~ending ~said =
  Printf.sprintf
    {|<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>The server does not start</title>
<style>
  :root { color-scheme: light dark; }
  body { font: 16px/1.5 system-ui, sans-serif; max-width: 60rem; margin: 12vh auto; padding: 0 1.5rem; }
  h1 { font-size: 1.4rem; }
  pre { font: 13px/1.6 ui-monospace, monospace; white-space: pre-wrap; padding: 1rem; border-left: 3px solid #c2410c; background: #8882; }
</style>
</head>
<body>
<h1>The server %s</h1>
<pre>%s</pre>
<p>This page shows the app as soon as it runs again.</p>
<script>
  setInterval(() => fetch(location, { cache: "no-store" }).then((answer) => { if (!answer.headers.has("x-fennec-down")) location.reload(); }, () => {}), 500);
</script>
</body>
</html>
|}
    (escaped ending)
    (escaped (String.concat "\n" said))

let response ~ending ~said =
  let page = page ~ending ~said:(List.map Diagnostics.strip_ansi said) in
  Printf.sprintf "HTTP/1.1 503 Service Unavailable\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: %d\r\nCache-Control: no-store\r\nX-Fennec-Down: 1\r\nConnection: close\r\n\r\n%s" (String.length page) page

let%test "what the server said is text, and the length is right" =
  let said = response ~ending:"exited with code 2" ~said:[ "\027[31mFatal\027[0m: <b> & more" ] in
  let head = Option.get (Diagnostics.find_sub said "\r\n\r\n") in
  Hunt_unit.contains said "Fatal: &lt;b&gt; &amp; more" && Hunt_unit.contains said (Printf.sprintf "Content-Length: %d\r\n" (String.length said - head - 4))
