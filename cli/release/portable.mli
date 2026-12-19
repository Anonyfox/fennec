(** The release binary's non-system dynamic libraries (otool -L / ldd), each one a library the deploy
    box must have. Empty = it runs on a box with only the OS. *)
val foreign : exe:string -> string list
