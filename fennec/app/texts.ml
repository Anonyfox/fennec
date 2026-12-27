include Fennec_texts

let during = Fennec_translations.during
let for_somebody lang f = match lang with Some lang -> during lang f | None -> f ()
