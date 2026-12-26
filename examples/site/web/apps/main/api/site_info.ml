(* The same value that site_card.mlx shows, for other programs. *)
let get conn = Conn.json conn (Fennec.Sift.encode_json Site_info.codec Site_info.current)
