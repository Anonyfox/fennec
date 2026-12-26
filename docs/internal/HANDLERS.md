# A page that does something is one file

A page with a `load`, or a form with its `submit`, is one `.mlx` at its address: what it needs, what it shows and what it does with the answer. This is on
purpose, and may not get weaker. Whoever opens the file, a person or an agent, has the whole of it in front of them. A form whose handler is somewhere else gets
a field here and is forgotten there.

How it is written stands in [`handler.mli`](../../fennec/fur/handler/handler.mli), [`form.mli`](../../fennec/web/form.mli) and [`action.mli`](../../fennec/web/action.mli). This page
says why it works.

## What crosses over

`load` runs on the server, `view` on both sides. Between them goes one value, the page's `type t`, and it goes by its codec. Nothing else can: a connection,
a secret or a query has no codec, so a page that would hand one over does not compile, and `Server_only` takes the codec from what must not have one. The ppx
then takes `load` and `submit` out of the browser's copy, with all that only they use.

Live data and behaviour do not cross either. The page subscribes again, on the other side, and finds what the server has sent along.

A form has no script at all. It is HTML that is sent, answered with a redirect, or shown again with what was written in it.

## What stands around it

The page is drawn first, with its status and all it says, and then the layouts around it, each of which shows what is in it with `outlet ()`. In the `<head>` the page
has the last word. The form that comes back and a `page …` stand in the same frame. What is not there stands in the layout of the app alone: whose tabs would these
be?

A page cannot name its layouts. From inside of a folder OCaml finds only the nearest one, so `Routes` knows them all and calls `serve` with them. It gives the
page the router of its app as well, so a link in a form is checked as one in any other page. And since only `Routes` can call `serve`, nobody mounts a page past its
guards: a second address is said at the endpoint, `Fennec.endpoint "web" ~also:[ ("/hi/:name", "/greet") ] [ Routes.web ]`.

A layout may show what its `access` has proved, as a page does. A page that is `opened` has asked nobody for that, so such a page in such a layout is refused when the
server starts. In a live app a layout is drawn in the browser and gets no proof. The server is asked at its door: a link into it loads the page, and between its pages it
does not, so what was typed in it stays.

The layout is HTML there, also in a live app. The script of a page is for the page alone, and a form has none. A layout is links and forms, and those work.

## Several buttons: `let%action`

A page has one `submit`, and often more buttons: remove a member, change a role. Each is a `let%action` in the same file.

```ocaml
let%action set_role ~user here (role : Mate.role) =
  let mate = Team.set_role here.me here.pack.id user role in
  stay ~flash:(mate.handle ^ " is now " ^ Mate.role_label role) ()

let view … = <form method="post" action=(set_role ~user:m.user)><select name="role">…</select><button>Save</button></form>
```

- In the view it is its link, `?do=set_role&user=u1`. It has no path, so it is the page's own address, and the guards in front of that hold for it too.
- An argument with a label stands in the link. Behind what `access` has proved come the fields of the form by their names, or the whole form by its model.
- It answers as a `submit` does, and with `stay ()`: back to the page, with the query it had.
- What is refused is the alert of the page. A link that no page has written is a 404.
- A page with a `view` alone has actions too. Its app draws it, so an action there ends in `stay` or `redirect`, and has no `page` of its own.

A component has them as well, so "add to cart" is one file with its markup:

```ocaml
let access = may Access.save_search

let%action save ~query me =
  ignore (Alerts.save me (Finder.of_query query));
  stay ~flash:"Saved" ()

let make ~query () = <form method="post" action=(save ~query)><button>Email me new matches</button></form>
```

- It may stand on any page, also on one that is open to everybody. So it says itself who may, and does not compile without `access`. Otherwise a public page
  could be used to reach what a closed one guards.
- Its actions have an address of their own, `/_do/save_search/save?query=…`, on each endpoint that shows pages. What `access ~pack` asks for stands in every link of it.
- `stay ()` leads back to whatever page it stood on: path and query of the `Referer`, never another host. A guest is sent to sign in, and from there to that page.
- What depends on the page is better a function that the page gives (`examples/saas/web/components/member_table.mlx`): there the page's `access` counts.

`let%action[@limit 5, 1. /. 60.] report …` lets each visitor do it five times at once and then once a minute: somebody signed in, or an address. One more is a
refusal like any other. `let[@max_body 20 * 1024 * 1024] submit …` says how much may come, where it is 8 MB otherwise; what is larger is a 413 before it is sent. Both
stand at a `submit` or an action, and at anything else they are an error.

## Who asks, and for what, is known once

`access` has to find the order anyway to say whether it may be seen. So what it returns goes on: it is the first argument of `load`, of `submit`, of each action and
address, and of a `view` without a `load`. It is asked once for a request, and its type needs no annotation. A page that looked the order up again could forget the
question of whose it is; one that is given it has nothing to forget.

Where nothing is proved the argument is `()`. It is there all the same, so a page that gets an `access` later is told by the compiler where its proof goes.

A page of a live app is drawn in the browser too, where nobody has proved anything. A `view` with a proof is refused there: the data is published, or a `load` gives it.

## Tried, and not done

**An empty value made from the model**, for a page without its data. A page always has its data, or it is broken, and then it should say so. And the empty value
of a model is seldom a valid one: a name that may not be empty is.
