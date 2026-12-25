(* The typed-HTML element table — THE source of truth for the .mlx element surface. The fur ppx
   reads it to lower JSX straight to [Fur.h] calls (validating every attribute at compile time), and
   [gen/] renders [Fur_html] — the same typed elements as labeled functions, for hand-written .ml —
   from it. Add an element or attribute HERE; nothing else is edited by hand.

   Order matters: an element renders its attributes as [globals], then [events], then its own, then
   the spread tail — byte-identical SSR whichever path built it. *)

(* [Num]: an SVG length or number — an int, a float or a string ("50%"), rendered by [Fur.num].
   [Bool]: a boolean attribute — present means true ([disabled], [checked]). [Booleanish]: an ENUMERATED
   true/false attribute, always written out as "true" or "false" ([draggable]: a bare [draggable] means
   "auto", not true — React spells these the same way). *)
type kind = Str | Int | Num | Bool | Booleanish | Event
type attr = { label : string; name : string; kind : kind }
type element = { tag : string; void : bool; own : attr list }

let globals = [
  { label = "className"; name = "class"; kind = Str };
  { label = "id"; name = "id"; kind = Str };
  { label = "style"; name = "style"; kind = Str };
  { label = "title"; name = "title"; kind = Str };
  { label = "lang"; name = "lang"; kind = Str };
  { label = "dir"; name = "dir"; kind = Str };
  { label = "role"; name = "role"; kind = Str };
  { label = "slot"; name = "slot"; kind = Str };
  { label = "hidden"; name = "hidden"; kind = Bool };
  { label = "draggable"; name = "draggable"; kind = Booleanish };
  { label = "contenteditable"; name = "contenteditable"; kind = Str };
  { label = "spellcheck"; name = "spellcheck"; kind = Str };
  { label = "tabindex"; name = "tabindex"; kind = Int };
  { label = "accesskey"; name = "accesskey"; kind = Str };
  (* the virtual keyboard a phone shows ("numeric", "email", "search" …) and its Enter key's label *)
  { label = "inputmode"; name = "inputmode"; kind = Str };
  { label = "enterkeyhint"; name = "enterkeyhint"; kind = Str };
  { label = "autocapitalize"; name = "autocapitalize"; kind = Str };
  { label = "autofocus"; name = "autofocus"; kind = Bool };
  { label = "inert"; name = "inert"; kind = Bool };
  { label = "translate"; name = "translate"; kind = Str };
  { label = "popover"; name = "popover"; kind = Str } ]

let events = [
  { label = "onClick"; name = "click"; kind = Event };
  { label = "onInput"; name = "input"; kind = Event };
  { label = "onChange"; name = "change"; kind = Event };
  { label = "onSubmit"; name = "submit"; kind = Event };
  { label = "onKeydown"; name = "keydown"; kind = Event };
  { label = "onKeyup"; name = "keyup"; kind = Event };
  { label = "onKeypress"; name = "keypress"; kind = Event };
  { label = "onMousedown"; name = "mousedown"; kind = Event };
  { label = "onMouseup"; name = "mouseup"; kind = Event };
  { label = "onMousemove"; name = "mousemove"; kind = Event };
  { label = "onMouseover"; name = "mouseover"; kind = Event };
  { label = "onMouseout"; name = "mouseout"; kind = Event };
  { label = "onMouseenter"; name = "mouseenter"; kind = Event };
  { label = "onMouseleave"; name = "mouseleave"; kind = Event };
  { label = "onFocus"; name = "focus"; kind = Event };
  { label = "onBlur"; name = "blur"; kind = Event };
  { label = "onScroll"; name = "scroll"; kind = Event };
  { label = "onDblclick"; name = "dblclick"; kind = Event };
  { label = "onContextmenu"; name = "contextmenu"; kind = Event };
  (* HTML5 drag and drop — React's onDragStart/onDragOver/onDrop … (any casing is accepted) *)
  { label = "onDragstart"; name = "dragstart"; kind = Event };
  { label = "onDragend"; name = "dragend"; kind = Event };
  { label = "onDragenter"; name = "dragenter"; kind = Event };
  { label = "onDragleave"; name = "dragleave"; kind = Event };
  { label = "onDragover"; name = "dragover"; kind = Event };
  { label = "onDrop"; name = "drop"; kind = Event } ]

let elements = [
  { tag = "a"; void = false; own = [ { label = "href"; name = "href"; kind = Str }; { label = "target"; name = "target"; kind = Str }; { label = "rel"; name = "rel"; kind = Str }; { label = "download"; name = "download"; kind = Str }; { label = "type_"; name = "type"; kind = Str } ] };
  { tag = "abbr"; void = false; own = [  ] };
  { tag = "address"; void = false; own = [  ] };
  { tag = "area"; void = true; own = [ { label = "href"; name = "href"; kind = Str }; { label = "alt"; name = "alt"; kind = Str }; { label = "shape"; name = "shape"; kind = Str }; { label = "coords"; name = "coords"; kind = Str } ] };
  { tag = "article"; void = false; own = [  ] };
  { tag = "aside"; void = false; own = [  ] };
  { tag = "audio"; void = false; own = [ { label = "src"; name = "src"; kind = Str }; { label = "controls"; name = "controls"; kind = Bool }; { label = "autoplay"; name = "autoplay"; kind = Bool }; { label = "loop"; name = "loop"; kind = Bool }; { label = "muted"; name = "muted"; kind = Bool }; { label = "preload"; name = "preload"; kind = Str }; { label = "onLoadedmetadata"; name = "loadedmetadata"; kind = Event }; { label = "onPlay"; name = "play"; kind = Event }; { label = "onPause"; name = "pause"; kind = Event }; { label = "onEnded"; name = "ended"; kind = Event }; { label = "onTimeupdate"; name = "timeupdate"; kind = Event }; { label = "onError"; name = "error"; kind = Event } ] };
  { tag = "b"; void = false; own = [  ] };
  { tag = "bdi"; void = false; own = [  ] };
  { tag = "bdo"; void = false; own = [  ] };
  { tag = "blockquote"; void = false; own = [ { label = "cite"; name = "cite"; kind = Str } ] };
  { tag = "br"; void = true; own = [  ] };
  { tag = "button"; void = false; own = [ { label = "type_"; name = "type"; kind = Str }; { label = "disabled"; name = "disabled"; kind = Bool }; { label = "name"; name = "name"; kind = Str }; { label = "value"; name = "value"; kind = Str }; { label = "form"; name = "form"; kind = Str } ] };
  { tag = "canvas"; void = false; own = [ { label = "width"; name = "width"; kind = Int }; { label = "height"; name = "height"; kind = Int } ] };
  { tag = "caption"; void = false; own = [  ] };
  { tag = "cite"; void = false; own = [  ] };
  { tag = "code"; void = false; own = [  ] };
  { tag = "col"; void = true; own = [ { label = "span"; name = "span"; kind = Int } ] };
  { tag = "colgroup"; void = false; own = [ { label = "span"; name = "span"; kind = Int } ] };
  { tag = "data"; void = false; own = [ { label = "value"; name = "value"; kind = Str } ] };
  { tag = "dd"; void = false; own = [  ] };
  { tag = "del"; void = false; own = [  ] };
  { tag = "details"; void = false; own = [ { label = "open_"; name = "open"; kind = Bool }; { label = "onToggle"; name = "toggle"; kind = Event } ] };
  { tag = "dfn"; void = false; own = [  ] };
  { tag = "dialog"; void = false; own = [ { label = "open_"; name = "open"; kind = Bool }; { label = "onClose"; name = "close"; kind = Event }; { label = "onCancel"; name = "cancel"; kind = Event } ] };
  { tag = "div"; void = false; own = [  ] };
  { tag = "dl"; void = false; own = [  ] };
  { tag = "dt"; void = false; own = [  ] };
  { tag = "em"; void = false; own = [  ] };
  { tag = "embed"; void = true; own = [ { label = "src"; name = "src"; kind = Str }; { label = "type_"; name = "type"; kind = Str }; { label = "width"; name = "width"; kind = Int }; { label = "height"; name = "height"; kind = Int } ] };
  { tag = "fieldset"; void = false; own = [ { label = "disabled"; name = "disabled"; kind = Bool }; { label = "name"; name = "name"; kind = Str } ] };
  { tag = "figcaption"; void = false; own = [  ] };
  { tag = "figure"; void = false; own = [  ] };
  { tag = "footer"; void = false; own = [  ] };
  { tag = "form"; void = false; own = [ { label = "action"; name = "action"; kind = Str }; { label = "method_"; name = "method"; kind = Str }; { label = "enctype"; name = "enctype"; kind = Str }; { label = "target"; name = "target"; kind = Str }; { label = "autocomplete"; name = "autocomplete"; kind = Str }; { label = "novalidate"; name = "novalidate"; kind = Bool } ] };
  { tag = "h1"; void = false; own = [  ] };
  { tag = "h2"; void = false; own = [  ] };
  { tag = "h3"; void = false; own = [  ] };
  { tag = "h4"; void = false; own = [  ] };
  { tag = "h5"; void = false; own = [  ] };
  { tag = "h6"; void = false; own = [  ] };
  { tag = "header"; void = false; own = [  ] };
  { tag = "hgroup"; void = false; own = [  ] };
  { tag = "hr"; void = true; own = [  ] };
  { tag = "i"; void = false; own = [  ] };
  { tag = "iframe"; void = false; own = [ { label = "src"; name = "src"; kind = Str }; { label = "width"; name = "width"; kind = Int }; { label = "height"; name = "height"; kind = Int }; { label = "loading"; name = "loading"; kind = Str }; { label = "allow"; name = "allow"; kind = Str }; { label = "onLoad"; name = "load"; kind = Event } ] };
  { tag = "img"; void = true; own = [ { label = "src"; name = "src"; kind = Str }; { label = "alt"; name = "alt"; kind = Str }; { label = "width"; name = "width"; kind = Int }; { label = "height"; name = "height"; kind = Int }; { label = "loading"; name = "loading"; kind = Str }; { label = "srcset"; name = "srcset"; kind = Str }; { label = "sizes"; name = "sizes"; kind = Str }; { label = "onLoad"; name = "load"; kind = Event }; { label = "onError"; name = "error"; kind = Event } ] };
  { tag = "input"; void = true; own = [ { label = "type_"; name = "type"; kind = Str }; { label = "value"; name = "value"; kind = Str }; { label = "placeholder"; name = "placeholder"; kind = Str }; { label = "name"; name = "name"; kind = Str }; { label = "checked"; name = "checked"; kind = Bool }; { label = "disabled"; name = "disabled"; kind = Bool }; { label = "readonly"; name = "readonly"; kind = Bool }; { label = "required"; name = "required"; kind = Bool }; { label = "min"; name = "min"; kind = Str }; { label = "max"; name = "max"; kind = Str }; { label = "step"; name = "step"; kind = Str }; { label = "pattern"; name = "pattern"; kind = Str }; { label = "autocomplete"; name = "autocomplete"; kind = Str }; { label = "multiple"; name = "multiple"; kind = Bool }; { label = "accept"; name = "accept"; kind = Str }; { label = "maxlength"; name = "maxlength"; kind = Int }; { label = "minlength"; name = "minlength"; kind = Int }; { label = "size"; name = "size"; kind = Int }; { label = "list"; name = "list"; kind = Str } ] };
  { tag = "ins"; void = false; own = [  ] };
  { tag = "kbd"; void = false; own = [  ] };
  { tag = "label"; void = false; own = [ { label = "htmlFor"; name = "for"; kind = Str } ] };
  { tag = "legend"; void = false; own = [  ] };
  { tag = "li"; void = false; own = [ { label = "value"; name = "value"; kind = Int } ] };
  { tag = "main"; void = false; own = [  ] };
  { tag = "mark"; void = false; own = [  ] };
  { tag = "menu"; void = false; own = [  ] };
  { tag = "meter"; void = false; own = [ { label = "value"; name = "value"; kind = Str }; { label = "min"; name = "min"; kind = Str }; { label = "max"; name = "max"; kind = Str }; { label = "low"; name = "low"; kind = Str }; { label = "high"; name = "high"; kind = Str } ] };
  { tag = "nav"; void = false; own = [  ] };
  { tag = "ol"; void = false; own = [ { label = "start"; name = "start"; kind = Int }; { label = "reversed"; name = "reversed"; kind = Bool }; { label = "type_"; name = "type"; kind = Str } ] };
  { tag = "optgroup"; void = false; own = [ { label = "label"; name = "label"; kind = Str }; { label = "disabled"; name = "disabled"; kind = Bool } ] };
  { tag = "option"; void = false; own = [ { label = "value"; name = "value"; kind = Str }; { label = "selected"; name = "selected"; kind = Bool }; { label = "disabled"; name = "disabled"; kind = Bool }; { label = "label"; name = "label"; kind = Str } ] };
  { tag = "output"; void = false; own = [ { label = "htmlFor"; name = "for"; kind = Str }; { label = "name"; name = "name"; kind = Str } ] };
  { tag = "p"; void = false; own = [  ] };
  { tag = "picture"; void = false; own = [  ] };
  { tag = "pre"; void = false; own = [  ] };
  { tag = "progress"; void = false; own = [ { label = "value"; name = "value"; kind = Str }; { label = "max"; name = "max"; kind = Str } ] };
  { tag = "q"; void = false; own = [  ] };
  { tag = "rp"; void = false; own = [  ] };
  { tag = "rt"; void = false; own = [  ] };
  { tag = "ruby"; void = false; own = [  ] };
  { tag = "s"; void = false; own = [  ] };
  { tag = "samp"; void = false; own = [  ] };
  { tag = "section"; void = false; own = [  ] };
  { tag = "select"; void = false; own = [ { label = "name"; name = "name"; kind = Str }; { label = "multiple"; name = "multiple"; kind = Bool }; { label = "disabled"; name = "disabled"; kind = Bool }; { label = "required"; name = "required"; kind = Bool }; { label = "size"; name = "size"; kind = Int } ] };
  { tag = "small"; void = false; own = [  ] };
  { tag = "source"; void = true; own = [ { label = "src"; name = "src"; kind = Str }; { label = "type_"; name = "type"; kind = Str }; { label = "srcset"; name = "srcset"; kind = Str }; { label = "media"; name = "media"; kind = Str } ] };
  { tag = "span"; void = false; own = [  ] };
  { tag = "strong"; void = false; own = [  ] };
  { tag = "sub"; void = false; own = [  ] };
  { tag = "summary"; void = false; own = [  ] };
  { tag = "sup"; void = false; own = [  ] };
  { tag = "table"; void = false; own = [  ] };
  { tag = "tbody"; void = false; own = [  ] };
  { tag = "td"; void = false; own = [ { label = "colspan"; name = "colspan"; kind = Int }; { label = "rowspan"; name = "rowspan"; kind = Int }; { label = "headers"; name = "headers"; kind = Str } ] };
  { tag = "textarea"; void = false; own = [ { label = "name"; name = "name"; kind = Str }; { label = "rows"; name = "rows"; kind = Int }; { label = "cols"; name = "cols"; kind = Int }; { label = "placeholder"; name = "placeholder"; kind = Str }; { label = "disabled"; name = "disabled"; kind = Bool }; { label = "readonly"; name = "readonly"; kind = Bool }; { label = "required"; name = "required"; kind = Bool }; { label = "value"; name = "value"; kind = Str }; { label = "maxlength"; name = "maxlength"; kind = Int }; { label = "minlength"; name = "minlength"; kind = Int }; { label = "autocomplete"; name = "autocomplete"; kind = Str }; { label = "wrap"; name = "wrap"; kind = Str } ] };
  { tag = "tfoot"; void = false; own = [  ] };
  { tag = "th"; void = false; own = [ { label = "colspan"; name = "colspan"; kind = Int }; { label = "rowspan"; name = "rowspan"; kind = Int }; { label = "scope"; name = "scope"; kind = Str }; { label = "headers"; name = "headers"; kind = Str } ] };
  { tag = "thead"; void = false; own = [  ] };
  { tag = "time"; void = false; own = [ { label = "datetime"; name = "datetime"; kind = Str } ] };
  { tag = "tr"; void = false; own = [  ] };
  { tag = "track"; void = true; own = [ { label = "src"; name = "src"; kind = Str }; { label = "kind"; name = "kind"; kind = Str }; { label = "srclang"; name = "srclang"; kind = Str }; { label = "label"; name = "label"; kind = Str }; { label = "default"; name = "default"; kind = Bool } ] };
  { tag = "u"; void = false; own = [  ] };
  { tag = "ul"; void = false; own = [  ] };
  { tag = "var"; void = false; own = [  ] };
  { tag = "video"; void = false; own = [ { label = "src"; name = "src"; kind = Str }; { label = "controls"; name = "controls"; kind = Bool }; { label = "autoplay"; name = "autoplay"; kind = Bool }; { label = "loop"; name = "loop"; kind = Bool }; { label = "muted"; name = "muted"; kind = Bool }; { label = "poster"; name = "poster"; kind = Str }; { label = "width"; name = "width"; kind = Int }; { label = "height"; name = "height"; kind = Int }; { label = "preload"; name = "preload"; kind = Str }; { label = "onLoadedmetadata"; name = "loadedmetadata"; kind = Event }; { label = "onPlay"; name = "play"; kind = Event }; { label = "onPause"; name = "pause"; kind = Event }; { label = "onEnded"; name = "ended"; kind = Event }; { label = "onTimeupdate"; name = "timeupdate"; kind = Event }; { label = "onError"; name = "error"; kind = Event } ] };
  { tag = "wbr"; void = true; own = [  ] };
  { tag = "html"; void = false; own = [  ] };
  { tag = "head"; void = false; own = [  ] };
  { tag = "body"; void = false; own = [  ] };
  { tag = "title"; void = false; own = [  ] };
  { tag = "style"; void = false; own = [ { label = "type_"; name = "type"; kind = Str } ] };
  { tag = "script"; void = false; own = [ { label = "src"; name = "src"; kind = Str }; { label = "type_"; name = "type"; kind = Str }; { label = "async"; name = "async"; kind = Bool }; { label = "defer"; name = "defer"; kind = Bool }; { label = "crossorigin"; name = "crossorigin"; kind = Str }; { label = "integrity"; name = "integrity"; kind = Str }; { label = "nomodule"; name = "nomodule"; kind = Bool }; { label = "referrerpolicy"; name = "referrerpolicy"; kind = Str }; { label = "fetchpriority"; name = "fetchpriority"; kind = Str }; { label = "blocking"; name = "blocking"; kind = Str } ] };
  { tag = "meta"; void = true; own = [ { label = "charset"; name = "charset"; kind = Str }; { label = "name"; name = "name"; kind = Str }; { label = "content"; name = "content"; kind = Str }; { label = "property"; name = "property"; kind = Str }; { label = "http_equiv"; name = "http-equiv"; kind = Str }; { label = "media"; name = "media"; kind = Str } ] };
  { tag = "link"; void = true; own = [ { label = "rel"; name = "rel"; kind = Str }; { label = "href"; name = "href"; kind = Str }; { label = "type_"; name = "type"; kind = Str }; { label = "as_"; name = "as"; kind = Str }; { label = "crossorigin"; name = "crossorigin"; kind = Str }; { label = "sizes"; name = "sizes"; kind = Str }; { label = "media"; name = "media"; kind = Str }; { label = "hreflang"; name = "hreflang"; kind = Str }; { label = "integrity"; name = "integrity"; kind = Str }; { label = "referrerpolicy"; name = "referrerpolicy"; kind = Str }; { label = "fetchpriority"; name = "fetchpriority"; kind = Str }; { label = "imagesrcset"; name = "imagesrcset"; kind = Str }; { label = "imagesizes"; name = "imagesizes"; kind = Str }; { label = "blocking"; name = "blocking"; kind = Str }; { label = "disabled"; name = "disabled"; kind = Bool } ] } ]

(* ── SVG ───────────────────────────────────────────────────────────────────────────────────────────
   The drawing vocabulary of inline SVG — charts, icons, diagrams — written in .mlx like any element:
   <svg viewBox="0 0 100 20"><rect x=(4) width=(w) height=(12) fill="currentColor" /></svg>. The
   reconciler creates them in the SVG namespace (and <foreignObject>'s children back in HTML). Multi-word
   attributes take React's camelCase or the underscore spelling ([strokeWidth] or [stroke_width] →
   stroke-width); SVG's own camelCase names stay as they are ([viewBox], [gradientUnits]). *)

let a label name kind = { label; name; kind }
let str l = a l l Str
let num l = a l l Num
(* a dashed SVG name under its underscore label: stroke_width -> stroke-width *)
let dashed kind l = a l (String.map (function '_' -> '-' | c -> c) l) kind

(* presentation attributes: every shape, group and text takes them *)
let presentation =
  [ str "fill"; dashed Num "fill_opacity"; dashed Str "fill_rule"; str "stroke"; dashed Num "stroke_width";
    dashed Num "stroke_opacity"; dashed Str "stroke_linecap"; dashed Str "stroke_linejoin"; dashed Str "stroke_dasharray";
    dashed Num "stroke_dashoffset"; dashed Num "stroke_miterlimit"; num "opacity"; str "transform"; dashed Str "transform_origin";
    dashed Str "clip_path"; dashed Str "clip_rule"; str "mask"; str "filter"; dashed Str "marker_start"; dashed Str "marker_mid";
    dashed Str "marker_end"; dashed Str "vector_effect"; dashed Str "pointer_events"; str "visibility"; str "display";
    str "cursor"; str "color"; dashed Str "shape_rendering" ]

let font =
  [ dashed Str "font_family"; dashed Num "font_size"; dashed Str "font_weight"; dashed Str "font_style";
    dashed Str "text_anchor"; dashed Str "dominant_baseline"; dashed Str "alignment_baseline"; dashed Num "letter_spacing";
    dashed Str "text_decoration"; dashed Str "paint_order" ]

let box = [ num "x"; num "y"; num "width"; num "height" ]
let shape own = presentation @ own @ [ num "pathLength" ]
let el tag own = { tag; void = false; own }

let svg_elements =
  [ el "svg" ([ str "viewBox"; str "xmlns"; str "preserveAspectRatio" ] @ box @ presentation @ font);
    el "g" (presentation @ font);
    el "defs" [];
    el "symbol" ([ str "viewBox"; str "preserveAspectRatio" ] @ box @ presentation);
    el "use" ([ str "href" ] @ box @ presentation);
    el "path" (shape [ str "d" ]);
    el "rect" (shape (box @ [ num "rx"; num "ry" ]));
    el "circle" (shape [ num "cx"; num "cy"; num "r" ]);
    el "ellipse" (shape [ num "cx"; num "cy"; num "rx"; num "ry" ]);
    el "line" (shape [ num "x1"; num "y1"; num "x2"; num "y2" ]);
    el "polyline" (shape [ str "points" ]);
    el "polygon" (shape [ str "points" ]);
    el "text" (presentation @ font @ [ num "x"; num "y"; num "dx"; num "dy"; str "rotate"; num "textLength"; str "lengthAdjust" ]);
    el "tspan" (presentation @ font @ [ num "x"; num "y"; num "dx"; num "dy"; str "rotate"; num "textLength"; str "lengthAdjust" ]);
    el "textPath" (presentation @ font @ [ str "href"; num "startOffset"; a "method_" "method" Str; str "spacing"; str "side" ]);
    el "desc" [];
    el "image" ([ str "href"; str "preserveAspectRatio" ] @ box @ presentation);
    el "foreignObject" box;
    el "linearGradient" [ num "x1"; num "y1"; num "x2"; num "y2"; str "gradientUnits"; str "gradientTransform"; str "spreadMethod"; str "href" ];
    el "radialGradient" [ num "cx"; num "cy"; num "r"; num "fx"; num "fy"; num "fr"; str "gradientUnits"; str "gradientTransform"; str "spreadMethod"; str "href" ];
    el "stop" [ num "offset"; dashed Str "stop_color"; dashed Num "stop_opacity" ];
    el "clipPath" (str "clipPathUnits" :: presentation);
    el "mask" ([ str "maskUnits"; str "maskContentUnits" ] @ box);
    el "pattern" ([ str "viewBox"; str "patternUnits"; str "patternContentUnits"; str "patternTransform"; str "href" ] @ box);
    el "marker" ([ str "viewBox"; num "refX"; num "refY"; num "markerWidth"; num "markerHeight"; str "markerUnits"; str "orient" ] @ presentation) ]

let is_svg tag = List.exists (fun e -> e.tag = tag) svg_elements

let table =
  lazy
    (let t = Hashtbl.create 160 in
     List.iter (fun e -> Hashtbl.replace t e.tag e) (elements @ svg_elements);
     t)
let find tag = Hashtbl.find_opt (Lazy.force table) tag
let attrs e = globals @ events @ e.own
