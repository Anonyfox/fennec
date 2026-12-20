(** Browser tests against a real Chrome — the page DSL ({!Driver.Make}) over the CDP backend. Open it in a
    [let%browser] and pipe the [page]: every step waits for its condition, records itself, and on a
    failure explains the page it saw.
    {[
      open Fennec_hunt.Live

      let%browser "apply with a CV" = fun page ->
        page
        |> goto "/apply/night-watch"
        |> fill "input[name=name]" "Rumi"
        |> upload "input[name=cv]" ~filename:"cv.pdf" ~content_type:"application/pdf" pdf
        |> click "form button[type=submit]"
        |> expect_text ".notice" "Your application is in"
        |> ignore
    ]} *)

include module type of Driver.Make (Cdp_backend)

(** [contains], [count_of], [index_of], [all_after], [url_encode] ([goto ("/login?next=" ^ url_encode at)])
    — the same helpers in every caliber ({!Fennec_hunt_text}). *)
include module type of Fennec_hunt_text

(** Wait for the Fur client to finish hydrating (signals live, handlers attached, the DDP socket open)
    — right after the first {!goto} of an interactive app page. A page that ships no JavaScript has
    nothing to wait for. *)
val hydrated : page -> page
