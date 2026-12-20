(* The morning view: real SVG bars (Fur's SVG in .mlx), one per stage and one per weekday, each scaled
   to its value; the tiles; the deals gone quiet, linked to their dens. *)
open Fennec_hunt.Live

let%browser "the dashboard draws its numbers as SVG" = fun page ->
  page
  |> Bb.sign_in "mara"
  |> expect_count "svg[data-bars] g[data-bar]" 12
  |> expect_js ~descr:"bars are SVG elements, not HTML" "document.querySelector('svg[data-bars] rect').namespaceURI === 'http://www.w3.org/2000/svg'"
  |> expect_js ~descr:"the widest bar is the largest value"
       "(() => { const gs = [...document.querySelector('svg[data-bars]').querySelectorAll('g[data-bar]')]; \
        const w = g => g.querySelectorAll('rect')[1].getAttribute('width') * 1; \
        const top = gs.reduce((a, g) => (g.dataset.value * 1 > a.dataset.value * 1 ? g : a)); \
        return gs.every(g => w(g) <= w(top)); })()"
  |> expect_text "[data-tile=quiet] b" "4"
  |> expect_count "[data-quiet] a[href^='/dens/']" 4
  |> ignore
