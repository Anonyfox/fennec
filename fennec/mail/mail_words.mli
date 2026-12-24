(** Text in a header of a mail: it says there what it says, and begins no header of its own (RFC 5322, RFC 2047).

    {[ Mail_words.text "Grüße\r\nBcc: all@example.com" (* "=?UTF-8?B?R3LDvMOfZSAgQmNjOiBhbGxAZXhhbXBsZS5jb20=?=" *) ]} *)

(** On one line: a line break, or another control character, is a space. So a header that somebody has written over several lines
    stays the same header. *)
val line : string -> string

(** Whether a header can have it as it is: plain letters, not longer than a line may be, and nothing that is read as something else. *)
val plain : string -> bool

(** One {!line} for a header: as it is if it is {!plain}, or else in the words of RFC 2047, that every mail program shows as text. *)
val text : string -> string
