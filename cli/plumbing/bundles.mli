val goes_to : string -> string option
(** Where a page finds one of the files that are made for it: [shop.bc.js] is [shop/main.js], [shop.css] is [shop/main.css], [shop.vendor.js] is [shop/vendor.js], and [shop.de.texts.js], what it says in
    German, is [shop/de.js]. [None]: it is only on the way to one of these. *)
