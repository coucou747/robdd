(** Read and update the local MCC catalogue. *)

type kind = PT | Colored | Unknown
type instance = {
  id : string;
  edition : int;
  family : string;
  model_path : string;
  sha256 : string;
  kind : kind;
  places : int;
  transitions : int;
  properties : Yojson.Safe.t list;
  metadata : Yojson.Safe.t list;
  provenance : Yojson.Safe.t;
}

(** Build the catalogue index for the selected edition. *)
val index : ?edition:int -> unit -> unit

(** Read and parse the supplied input file; I/O and validation failures propagate. *)
val load : ?path:string -> unit -> instance list
