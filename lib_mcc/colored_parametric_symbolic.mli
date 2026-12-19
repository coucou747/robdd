(** Parametric colored reachability, upper bounds and liveness. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Model = Colored_pnml.Model
module P = Colored_pnml.Parametric
module M = Model.Int_map
module I = Model.Int_set
module Simulation = Colored_pnml.Simulation
module B : module type of Robdds.Table.Make(Symbolic.V)

exception Unsupported of string
exception Budget

(** Reject inputs that do not satisfy the module's supported structural conditions. *)
val require : bool -> string -> unit
type storage = Fixed of Model.tokens | Packed of int | Counters
type field = {
  ranks : int array;
  capacity : Z.t;
  packed : bool;
  old : int array;
  next : int array;
}
type place = { storage : storage; fields : field array; }
type layout = {
  places : place array;
  bits : int;
  bounds : Z.t option array;
}

(** Return the retained coordinate allocation. *)
val layout :
  check:(unit -> unit) ->
  Colored_pnml.Model.t ->
  Colored_capacity.P.event array ->
  Colored_capacity.Net.t -> layout

(** Return the encoded bit coordinates. *)
val bits : B.var array -> B.t array

(** Compute the number of bits required for the exact nonnegative bound. *)
val width : Z.t -> int

(** Read the indexed retained value. *)
val get : place -> int -> (field * int) option

(** Return the symbolic token expression for the supplied place and colored binding. *)
val tokens : bool -> place -> M.key -> B.t array * Z.t

(** Compute initialize using the checked colored parametric symbolic representation. *)
val initialize : Model.t -> layout -> B.t

(** Add or intern the supplied value in the owning structure. *)
val add : B.t array * Z.t -> B.t array * Z.t -> B.t array * Z.t

(** Compile a checked relation partition for the supplied colored binding support. *)
val partition :
  check:(unit -> unit) ->
  Model.t ->
  layout -> P.event -> M.key array -> B.VarsSet.t * int B.VarsMap.t * B.t

(** Estimate the relation partition requirements of the colored layout. *)
val estimate_partitions :
  Model.t -> layout -> P.event array -> (I.elt list * Z.t) array

(** Execute this module's solving stage using the supplied model, context and callbacks. *)
val solve :
  ?admit:(bits:int -> partitions:Z.t -> unit) ->
  check:(unit -> unit) ->
  memory:int ->
  progress:(details:(string * ([> `Int of int | `String of string ] as 'a))
                    list ->
            string -> unit) ->
  on_bound:('b -> Z.t -> unit) ->
  known:('b * Z.t) list ->
  Model.t ->
  Colored_capacity.Net.t ->
  ('b * int list) list -> ('b * Z.t) list * (string * 'a) list

(** Check the supplied liveness obligations in the supported representation. *)
val liveness :
  check:(unit -> unit) ->
  memory:int ->
  progress:(details:(string * ([> `Int of int | `String of string ] as 'a))
                    list ->
            string -> unit) ->
  Model.t ->
  Colored_capacity.Net.t -> string option * (string * 'a) list
