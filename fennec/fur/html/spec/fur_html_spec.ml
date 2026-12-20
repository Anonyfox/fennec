(* The typed-HTML element table — THE source of truth for the .mlx element surface. The fur ppx
   reads it to lower JSX straight to [Fur.h] calls (validating every attribute at compile time), and
   [gen/] renders [Fur_html] — the same typed elements as labeled functions, for hand-written .ml —
   from it. Add an element or attribute HERE; nothing else is edited by hand.

   Order matters: an element renders its attributes as [globals], then [events], then its own, then
   the spread tail — byte-identical SSR whichever path built it. *)

(* [Bool]: a boolean attribute — present means true ([disabled], [checked]). [Booleanish]: an ENUMERATED
   true/false attribute, always written out as "true" or "false" ([draggable]: a bare [draggable] means
   "auto", not true — React spells these the same way). *)
type kind = Str | Int | Bool | Booleanish | Event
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
  { label = "accesskey"; name = "accesskey"; kind = Str } ]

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
  { tag = "audio"; void = false; own = [ { label = "src"; name = "src"; kind = Str }; { label = "controls"; name = "controls"; kind = Bool }; { label = "autoplay"; name = "autoplay"; kind = Bool }; { label = "loop"; name = "loop"; kind = Bool }; { label = "muted"; name = "muted"; kind = Bool }; { label = "preload"; name = "preload"; kind = Str } ] };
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
  { tag = "details"; void = false; own = [ { label = "open_"; name = "open"; kind = Bool } ] };
  { tag = "dfn"; void = false; own = [  ] };
  { tag = "dialog"; void = false; own = [ { label = "open_"; name = "open"; kind = Bool } ] };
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
  { tag = "iframe"; void = false; own = [ { label = "src"; name = "src"; kind = Str }; { label = "width"; name = "width"; kind = Int }; { label = "height"; name = "height"; kind = Int }; { label = "loading"; name = "loading"; kind = Str }; { label = "allow"; name = "allow"; kind = Str } ] };
  { tag = "img"; void = true; own = [ { label = "src"; name = "src"; kind = Str }; { label = "alt"; name = "alt"; kind = Str }; { label = "width"; name = "width"; kind = Int }; { label = "height"; name = "height"; kind = Int }; { label = "loading"; name = "loading"; kind = Str }; { label = "srcset"; name = "srcset"; kind = Str }; { label = "sizes"; name = "sizes"; kind = Str } ] };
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
  { tag = "video"; void = false; own = [ { label = "src"; name = "src"; kind = Str }; { label = "controls"; name = "controls"; kind = Bool }; { label = "autoplay"; name = "autoplay"; kind = Bool }; { label = "loop"; name = "loop"; kind = Bool }; { label = "muted"; name = "muted"; kind = Bool }; { label = "poster"; name = "poster"; kind = Str }; { label = "width"; name = "width"; kind = Int }; { label = "height"; name = "height"; kind = Int }; { label = "preload"; name = "preload"; kind = Str } ] };
  { tag = "wbr"; void = true; own = [  ] };
  { tag = "html"; void = false; own = [  ] };
  { tag = "head"; void = false; own = [  ] };
  { tag = "body"; void = false; own = [  ] };
  { tag = "title"; void = false; own = [  ] };
  { tag = "style"; void = false; own = [ { label = "type_"; name = "type"; kind = Str } ] };
  { tag = "script"; void = false; own = [ { label = "src"; name = "src"; kind = Str }; { label = "type_"; name = "type"; kind = Str }; { label = "async"; name = "async"; kind = Bool }; { label = "defer"; name = "defer"; kind = Bool }; { label = "crossorigin"; name = "crossorigin"; kind = Str }; { label = "integrity"; name = "integrity"; kind = Str }; { label = "nomodule"; name = "nomodule"; kind = Bool }; { label = "referrerpolicy"; name = "referrerpolicy"; kind = Str }; { label = "fetchpriority"; name = "fetchpriority"; kind = Str }; { label = "blocking"; name = "blocking"; kind = Str } ] };
  { tag = "meta"; void = true; own = [ { label = "charset"; name = "charset"; kind = Str }; { label = "name"; name = "name"; kind = Str }; { label = "content"; name = "content"; kind = Str }; { label = "property"; name = "property"; kind = Str }; { label = "http_equiv"; name = "http-equiv"; kind = Str }; { label = "media"; name = "media"; kind = Str } ] };
  { tag = "link"; void = true; own = [ { label = "rel"; name = "rel"; kind = Str }; { label = "href"; name = "href"; kind = Str }; { label = "type_"; name = "type"; kind = Str }; { label = "as_"; name = "as"; kind = Str }; { label = "crossorigin"; name = "crossorigin"; kind = Str }; { label = "sizes"; name = "sizes"; kind = Str }; { label = "media"; name = "media"; kind = Str }; { label = "hreflang"; name = "hreflang"; kind = Str }; { label = "integrity"; name = "integrity"; kind = Str }; { label = "referrerpolicy"; name = "referrerpolicy"; kind = Str }; { label = "fetchpriority"; name = "fetchpriority"; kind = Str }; { label = "imagesrcset"; name = "imagesrcset"; kind = Str }; { label = "imagesizes"; name = "imagesizes"; kind = Str }; { label = "blocking"; name = "blocking"; kind = Str }; { label = "disabled"; name = "disabled"; kind = Bool } ] } ]

let table = lazy (let t = Hashtbl.create 128 in List.iter (fun e -> Hashtbl.replace t e.tag e) elements; t)
let find tag = Hashtbl.find_opt (Lazy.force table) tag
let attrs e = globals @ events @ e.own
