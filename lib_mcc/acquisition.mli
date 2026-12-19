(** Download and prepare catalogue inputs through the MCC data command. *)

(** Acquisition and indexing use the same safe, digest-checked implementation as the CLI. *)
val command : string list -> unit

(** Download the selected catalogue edition, enforcing byte and file-count limits. *)
val fetch :
  ?edition:int -> ?max_bytes:int64 -> ?max_files:int -> unit -> unit
