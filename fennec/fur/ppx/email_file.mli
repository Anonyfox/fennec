(** A mail, [web/emails/shipped.mlx]: its [subject] and its [view], with the same arguments. It gets

    {[ val mail_to : ?cc … -> Fennec.Mail.Address.t -> (arguments) -> Fennec.Mail.t
       val send_to : ?cc … -> Fennec.Mail.Address.t -> (arguments) -> unit ]}

    [web/emails/layout.mlx] says for all of them who they are from, and what stands around them. *)

open Ppxlib

val mail : loc:location -> structure -> structure
val layout : loc:location -> structure -> structure
