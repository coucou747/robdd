(** Recognize and count checked paired-transfer rings. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

type t = { blocks : int; pairs : Z.t; }
type block = { a : int; b : int; copy : int; }

(** The local increase distinguishes the three roles by incidence alone. *)
val increasing : Petri.transition -> block option

(** Recognize the module's structural pattern and validate its required certificates. *)
val detect : check:(unit -> unit) -> Petri.t -> t option

(** Count the represented states using the representation's exact interpretation. *)
val count : check:(unit -> unit) -> t -> Z.t * Z.t

(** Return the retained certificate or its diagnostic description. *)
val proof :
  t -> [> `Assoc of (string * [> `Int of int | `String of string ]) list ]
