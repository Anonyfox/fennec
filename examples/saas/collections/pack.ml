(* A pack — the tenant. Its id IS the accounts organization's id: who belongs, with which role, and the
   pending invites all live in accounts (the authority every guard asks — workflows/scoped.ml). This is
   the app's half of the tenant: its name as the tool shows it, its plan, and the weekly digest's
   bookmark.

   [plan] moves Free → Awaiting_provider (the alpha asked to upgrade; the payment seam takes it from
   there — workflows/packs.ml) → Pro. Until a provider confirms, the pack keeps the Free limits. *)

type plan = Free | Awaiting_provider [@name "awaiting-provider"] [@label "Free — upgrade pending"] | Pro [@@deriving model]

let%test "a plan is stored by its name" =
  List.map (Sift.encode_json plan_codec) [ Free; Awaiting_provider; Pro ] = [ {|"free"|}; {|"awaiting-provider"|}; {|"pro"|} ]

type t = {
  id : string;
  name : string; [@trim] [@non_empty] [@max_len 60]
  plan : plan;
  created_at : float;
  digest_at : float;  (* the last weekly digest covered everything up to here *)
}
[@@deriving collection ~name:"packs"]
