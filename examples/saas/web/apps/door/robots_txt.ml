let access = opened public

let get ~conn () = Conn.text conn "User-agent: *\nDisallow: /\n"
