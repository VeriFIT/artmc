(* Linked before the ARTMC modules, whose initialisers and main loops print to
   stdout: from here on fd 1 is stderr, and only [channel] reaches the real stdout. *)

let channel = Unix.out_channel_of_descr (Unix.dup Unix.stdout)
let () = Unix.dup2 Unix.stderr Unix.stdout
