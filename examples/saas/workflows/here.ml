(* What a page below /p/<pack> proves with [let access ~pack = Here.may Access.manage pack], and what its functions get: who asks, for which pack, and
   as what. Whoever does not belong to the pack gets the 404 of one that is not there. *)
module Accounts = Fennec.Accounts

type t = { me : string; pack : Pack.t; role : Mate.role }

let may permission pack =
  let me = Accounts.signed_in () in
  let role = Scoped.require ~uid:me pack permission in
  { me; pack = Packs.get pack; role }
