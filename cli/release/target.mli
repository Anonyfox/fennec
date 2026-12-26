(** What a release of the app is made of, and where that gets built. Nobody else in the release puts such a path together. *)

type t = {
  root : string;  (** the folder of the project, absolute *)
  name : string;  (** what the program is called: [server] *)
  home : string;  (** the app's folder, absolute, where what is made for it goes: [dist/] and the Dockerfile *)
  exe_target : string;  (** what dune is told to build, relative to the project *)
  built_exe : string;  (** the native program, absolute *)
  assets_ml : string;  (** the files that it has in it, as source. An app that only machines use may have none *)
  webroot : string;  (** the folder with these files, which may be missing as well *)
}

(** That of the app that this folder is in ({!Fennec_dev.App.find}). *)
val resolve : unit -> (t, string) result
