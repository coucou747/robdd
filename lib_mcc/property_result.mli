(** Typed property answers and verdict serialization. *)

type status =
    Unknown
  | Proved_true
  | Proved_false
  | Exact_value of Yojson.Safe.t
  | Timeout
  | Unsupported
type t = {
  id : string;
  status : status;
  proof : Yojson.Safe.t option;
  elapsed_seconds : float option;
  method_ : string option;
  model_version : string option;
}

(** Construct the checked structure from the supplied parameters. *)
val make :
  ?proof:Yojson.Safe.t ->
  ?elapsed_seconds:float ->
  ?method_:string -> ?model_version:string -> string -> status -> t

(** Convert a serialized verdict into a typed property result. *)
val of_verdict : string * Yojson.Safe.t -> t

(** Return or publish the established examination verdict. *)
val verdict : status -> Yojson.Safe.t option

(** Serialize typed property results into named verdicts. *)
val to_verdicts : t list -> (string * Yojson.Safe.t) list

(** Deliver an established property answer through the configured progress mechanism. *)
val publish : string * Yojson.Safe.t -> string * Yojson.Safe.t
