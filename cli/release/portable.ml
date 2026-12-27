(* See portable.mli. The release gate's last word on deployability: the binary's dynamic dependencies
   (otool -L on macOS, ldd on Linux), each classified system / foreign. A foreign one — a Homebrew
   dylib, a -dev package's .so — must exist on the deploy box, which is exactly what a self-contained
   release promises it need not. *)

(* the libraries any target box has: the OS frameworks + libc family (+ zlib, near-universal) *)
let system_linux =
  [ "linux-vdso"; "ld-linux"; "libc.so"; "libm.so"; "libdl.so"; "libpthread.so"; "librt.so"; "libresolv.so";
    "libgcc_s.so"; "libz.so" ]

let is_system path =
  String.starts_with ~prefix:"/usr/lib/" path
  || String.starts_with ~prefix:"/System/" path
  || List.exists (fun prefix -> String.starts_with ~prefix (Filename.basename path)) system_linux

(* the library paths out of otool -L / ldd output (pure) *)
let libraries_of_output text =
  String.split_on_char '\n' text
  |> List.filter_map (fun l ->
         let l = String.trim l in
         if l = "" || String.ends_with ~suffix:":" l || l = "statically linked" then None
         else
           (* ldd: "libgmp.so.10 => /usr/lib/x86_64-linux-gnu/libgmp.so.10 (0x…)"; otool: "/path (compat…)" *)
           let l = match String.index_opt l '>' with Some i -> String.trim (String.sub l (i + 1) (String.length l - i - 1)) | None -> l in
           match String.index_opt l ' ' with Some i -> Some (String.sub l 0 i) | None -> Some l)

let foreign_of_output text = List.filter (fun l -> not (is_system l)) (libraries_of_output text)

let%test "otool: only the Homebrew dylib is foreign" =
  foreign_of_output
    "server.exe:\n\t/usr/lib/libresolv.9.dylib (compatibility version 1.0.0)\n\t/System/Library/Frameworks/Security.framework/Versions/A/Security (c)\n\t/opt/homebrew/opt/gmp/lib/libgmp.10.dylib (compatibility version 16.0.0)\n\t/usr/lib/libSystem.B.dylib (c)\n"
  = [ "/opt/homebrew/opt/gmp/lib/libgmp.10.dylib" ]

let%test "ldd: libc family is system, a -dev package's .so is foreign" =
  foreign_of_output
    "\tlinux-vdso.so.1 (0x00007ffd)\n\tlibgmp.so.10 => /lib/x86_64-linux-gnu/libgmp.so.10 (0x00007f)\n\tlibm.so.6 => /lib/x86_64-linux-gnu/libm.so.6 (0x1)\n\tlibc.so.6 => /lib/x86_64-linux-gnu/libc.so.6 (0x2)\n\t/lib64/ld-linux-x86-64.so.2 (0x3)\n"
  = [ "/lib/x86_64-linux-gnu/libgmp.so.10" ]

let%test "one that needs nothing" = foreign_of_output "\tstatically linked\n" = []

let foreign ~exe =
  let tool = if Sys.file_exists "/usr/bin/otool" then "otool -L" else "ldd" in
  match Unix.open_process_in (Printf.sprintf "%s %s 2>/dev/null" tool (Filename.quote exe)) with
  | ic ->
    let text = In_channel.input_all ic in
    ignore (Unix.close_process_in ic);
    foreign_of_output text
  | exception _ -> []
