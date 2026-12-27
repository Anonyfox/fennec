(* What [fennec dev] and the parent of its servers and test runs say to each other, over one socket, as OCaml writes values. The parent is compiled
   where the app is, by its compiler, so nothing here is of a type that another version could see differently. *)

type fork = {
  number : int;  (** what the fork is called from then on *)
  folder : string;  (** where it runs *)
  settings : (string * string) list;  (** its environment, beside the parent's own *)
  list : int;  (** what it runs: {!Files}. The last one may stay as long as it wants: a server does *)
  after : int list;  (** the last one is run when these forks have ended *)
}

type request =
  | Load of string list  (** archives that every fork has from then on *)
  | Forget of string list  (** these files are not what they were *)
  | Listen of (Unix.sockaddr * bool) list  (** at these places and no others, for the servers to come; [true]: IPv6 only *)
  | Answer of string option
      (** to whoever comes to one of these places, as long as there is no server: this, once he has said what he wants. Without it he waits for the next server *)
  | Files of { list : int; files : string list }
      (** what this list is from then on, in the order in which they are run. It is nearly always the same, and in a large app longer than all else that is said. The last [most_lists] are known *)
  | Fork of fork
  | Again of { program : string array; env : string array }
      (** start as this program, without what is loaded. The process stays, with the places, the forks that run and this line, so nobody who comes notices *)

let most_lists = 8

type word =
  | Loaded of string option  (** or why not. Then it has ended *)
  | Began of { number : int; pid : int }
  | Ended of { number : int; status : Unix.process_status }

(* A fork calls at this address first, says its number and a line's end, and writes there whatever it has to say. *)
let address = "FENNEC_PARENT_ADDRESS"

(* The sockets that a server finds open: Fennec_host.Dev_proto reads them. *)
let sockets = "FENNEC_LISTEN_FDS"

(* Whom a server outlives by no more than a moment. *)
let parent = "FENNEC_DEV_PARENT"

(* This much of a fork's end says that its files did not fit together: nothing of the app has failed. *)
let does_not_fit = 75

let say line word =
  let text = Marshal.to_bytes word [] in
  let rec go from = if from < Bytes.length text then go (from + Unix.write line text from (Bytes.length text - from)) in
  go 0

(* One word and not a byte of the next, so whoever waits for the socket is woken by that.
   @raise End_of_file when the other side is gone *)
let hear line =
  let fill text from size =
    let rec go from left =
      if left > 0 then
        match Unix.read line text from left with
        | 0 | (exception Unix.Unix_error (ECONNRESET, _, _)) -> raise End_of_file
        | n -> go (from + n) (left - n)
        | exception Unix.Unix_error (EINTR, _, _) -> go from left
    in
    go from size
  in
  let head = Bytes.create Marshal.header_size in
  fill head 0 Marshal.header_size;
  let rest = Marshal.data_size head 0 in
  let text = Bytes.extend head 0 rest in
  fill text Marshal.header_size rest;
  Marshal.from_bytes text 0
