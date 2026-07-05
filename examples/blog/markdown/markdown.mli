(** A tiny, SAFE Markdown subset — the smallest correct path, not CommonMark. Pure (no deps), so it runs
    identically on the server (article render) and in the browser (the desk editor's live preview).

    ESCAPE-BY-DEFAULT is the security posture: every input byte is HTML-escaped first, so raw HTML (or a
    [<script>]) in an article is inert — only the tags THIS module emits are live. So the SSR render of an
    article body is safe to hand to [Fur.raw].

    Supported: [#]/[##]/[###] headings, [-]/[*] bullet lists, [1.] ordered lists, [>] blockquotes,
    fenced [```] code blocks, paragraphs, thematic breaks ([---]); inline [**bold**], [*italic*]/[_italic_],
    [`code`], and [[text](url)] links (http/https/mailto/relative only — a [javascript:] URL is dropped). *)

(** [to_html md] renders the Markdown source [md] to a safe HTML fragment. *)
val to_html : string -> string

(** [reading_minutes md] estimates reading time from the word count (≈200 wpm), min 1. *)
val reading_minutes : string -> int

(** [excerpt ?words md] is a plain-text (tag-free) summary of the first [words] (default 40) words of
    [md] — for meta descriptions and card teasers. *)
val excerpt : ?words:int -> string -> string
