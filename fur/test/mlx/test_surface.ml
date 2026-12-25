(* what is written, and what OCaml's parser gets of it *)
let reads cases =
  List.for_all
    (fun (source, expected) ->
      let text, _ = Fur_mlx.Surface.read source in
      text = expected || (Printf.printf "%s\n  is read as\n%s\n  instead of\n%s\n" source text expected; false))
    cases

let stay sources = reads (List.map (fun s -> (s, s)) sources)

let%test "text stands for itself, with keywords, signs and parentheses in it" =
  reads
    [ ("<h1>Welcome to Fennec</h1>", {|<h1>"Welcome to Fennec"</h1>|});
      ("<a>Sign in</a>", {|<a>"Sign in"</a>|});
      ("<p>use fun and match here</p>", {|<p>"use fun and match here"</p>|});
      ("<p>Hi, there: ok! 50% — a & b 🦊</p>", {|<p>"Hi, there: ok! 50% — a & b 🦊"</p>|});
      ("<p>a &gt; b</p>", {|<p>"a &gt; b"</p>|});
      ("<p>Call us (now) — it's free</p>", {|<p>"Call us (now) — it's free"</p>|});
      ("<p>f(x) = y (nested (deep))</p>", {|<p>"f(x) = y (nested (deep))"</p>|});
      ("<span>(get s)</span>", {|<span>"(get s)"</span>|});
      ({|<p>a \ b</p>|}, {|<p>"a \\ b"</p>|}) ]

let%test "{expr} is a value, whatever closes a brace inside of it" =
  reads
    [ ("<span>{!count}</span>", "<span>(!count)</span>");
      ({|<span>{label ^ ":"}</span>|}, {|<span>(label ^ ":")</span>|});
      ("<li>{f { a = 1; b = 2 }}</li>", "<li>(f { a = 1; b = 2 })</li>");
      ("<p>{ {|a}b|} }</p>", "<p>( {|a}b|} )</p>");
      ({|<p>{g "}"}</p>|}, {|<p>(g "}")</p>|});
      ("<p>{g '}' (* } *) x}</p>", "<p>(g '}' (* } *) x)</p>");
      ("<p>a {x} b</p>", {|<p>"a "(x)" b"</p>|});
      ("<p>Hi {name} (v2)!</p>", {|<p>"Hi "(name)" (v2)!"</p>|}) ]

let%test "elements in elements, with their text" =
  reads
    [ ("<div><p>one</p><span>two</span></div>", {|<div><p>"one"</p><span>"two"</span></div>|});
      ("<div><br/>after</div>", {|<div><br/>"after"</div>|});
      ("<div>hi <Counter/></div>", {|<div>"hi "<Counter/></div>|}) ]
  && stay [ "<div><Counter start=3 /></div>"; "<Foo.Bar x=1 />"; "<span></span>"; {|<h1>"Welcome"</h1>|} ]

let%test "elements in the value of an element, as deep as it goes" =
  reads
    [ ( "<nav>{each links (fun (href, label) -> <a href=href>{label}</a>)}</nav>",
        "<nav>(each links (fun (href, label) -> <a href=href>(label)</a>))</nav>" );
      ( "<span>{match x with None -> <b>none</b> | Some u -> <i>{name u}</i>}</span>",
        {|<span>(match x with None -> <b>"none"</b> | Some u -> <i>(name u)</i>)</span>|} );
      ("<ul>{each xs (fun x -> <li>row (#{x.id})</li>)}</ul>", {|<ul>(each xs (fun x -> <li>"row (#"(x.id)")"</li>))</ul>|});
      ( "<div>{each rows (fun r -> <tr>{each r.cells (fun c -> <td>{c}</td>)}</tr>)}</div>",
        "<div>(each rows (fun r -> <tr>(each r.cells (fun c -> <td>(c)</td>))</tr>))</div>" );
      ("<div>{wrap (<b>hi</b>)}</div>", {|<div>(wrap (<b>"hi"</b>))</div>|});
      ("<Card title=(<b>hi</b>) />", {|<Card title=(<b>"hi"</b>) />|}) ]

let%test "lines are joined, and only what is written in one line keeps its spaces" =
  reads
    [ ("<p>\n    line one\n\n    line two\n  </p>", {|<p>"line one line two"</p>|});
      ("<p>\r\n  one\r\n  two\r\n</p>", {|<p>"one two"</p>|});
      ("<div>\n  <p>{a}</p>\n  <p>{b}</p>\n</div>", "<div>\n  <p>(a)</p>\n  <p>(b)</p>\n</div>");
      ("<div><a/> <b/></div>", {|<div><a/>" "<b/></div>|});
      ("<p><i>{who}</i>  <b/></p>", {|<p><i>(who)</i>"  "<b/></p>|}) ]

let%test "a comment between elements is none of the text" =
  reads
    [ ("<p>Call (now) (* a note *)</p>", {|<p>"Call (now) "(* a note *)</p>|});
      ("<i>{a}   (* a note *)</i>", "<i>(a)   (* a note *)</i>") ]
  && stay [ "<p>(* only this *)</p>"; {|<i>"x"  (* a note *)  "y"</i>|}; "<i a=1 (* > *) b=2 />" ]

let%test "an attribute's value is any expression" =
  reads
    [ ({|<a href="/x" onClick=(go ())>label</a>|}, {|<a href="/x" onClick=(go ())>"label"</a>|});
      ("<input value={draft} disabled={not ok} />", "<input value=(draft) disabled=(not ok) />") ]
  && stay [ "<input disabled ?value />"; "<li key=(t.id) className=(cls) value=M.x.y />" ]

let%test "HTML's own names of attributes, but not in a component and not as a value" =
  reads
    [ ({|<div class="x">Hi</div>|}, {|<div className="x">"Hi"</div>|});
      ({|<label for="email" />|}, {|<label htmlFor="email" />|});
      ({|<input type="email" />|}, {|<input type_="email" />|});
      ({|<form method="post" />|}, {|<form method_="post" />|});
      ("<details open=true>x</details>", {|<details open_=true>"x"</details>|});
      ({|<b data-room=(r) aria-label="open" data-x-y="1" />|}, {|<b data_room=(r) aria_label="open" data_x_y="1" />|}) ]
  && stay [ {|<Widget type="primary" />|}; {|<script defer=true type_="text" />|} ]

let%test "a fragment is one where a value begins; elsewhere <> compares" =
  reads
    [ ("let v = <><b/><i/></>", "let v = <__frag><b/><i/></__frag>");
      ("let v = <></>", "let v = <__frag></__frag>");
      ("<div><><b/></></div>", "<div><__frag><b/></__frag></div>");
      ("<div>{if x then <><b/></> else <i/>}</div>", "<div>(if x then <__frag><b/></__frag> else <i/>)</div>");
      ("fun () -> <><b/></>", "fun () -> <__frag><b/></__frag>") ]
  && stay
       [ "a <> b"; "a<>b"; "(g a) <> b"; {|a <> "x"|}; "if a <> b then 1 else 2"; {|List.filter (( <> ) "") l|}; "let ne = (<>)" ]

let%test "all other OCaml stays as it is" =
  stay
    [ "let x = 1 + 2"; "a < b"; "r.x <- 5"; "a <= b || a lsl b > 0"; {|let s = "<div>{x}</div> \" <b>"|}; "let c = '<'"; "let c = '\"'";
      {|let c = '\'' and d = '\\' and e = '\n'|}; "let f (x : 'a) x' = x'"; {|(* a <div> with "a *) string" and {braces} *) let x = 1|};
      "(* outer (* inner <span> *) still outer *) let x = 1"; "(* '\"' *) let x = 1"; "let s = {|raw <div> {x}|}"; "let s = {js|こ <b>|js}";
      "[%%style {scss|\n.todo { color: #c0392b }\n.x:hover { opacity: .5 }\n|scss}]"; {|[%q title <> ""]|}; "type t = { a : int } [@@deriving model]" ]
  && reads [ ("let c = '<' in <p>x</p>", {|let c = '<' in <p>"x"</p>|}) ]

let%test "what is not closed goes to the parser as far as it is" =
  reads [ ("<p>oops {1 +", {|<p>"oops "(1 +|}); ("<p>{ {|x", "<p>( {|x"); ("<p", "<p"); ("<", "<"); ("<p>a</", {|<p>"a"</|}) ]
  && stay [ {|let s = "x\|}; "(* x"; "'\\"; "{a|" ]
