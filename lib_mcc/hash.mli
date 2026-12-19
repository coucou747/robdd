(** Streaming file hashes used for catalogue provenance. *)

(** Stream a file and return its hexadecimal SHA-256 digest. File I/O exceptions propagate. *)
val sha : string -> string
