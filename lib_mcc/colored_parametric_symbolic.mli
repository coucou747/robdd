(** Parametric colored reachability, upper bounds and liveness over a caller-owned ROBDD
    manager. MCC supplies C68MT so worker count and memory budget match the process. *)

module Model = Colored_pnml.Model

exception Unsupported of string
exception Budget

module Make (B : sig
  include Robdds.Intf.S with type var = int
  val with_native_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
end) : sig
  type storage = Fixed of Model.tokens | Packed of int | Counters
  type field = {ranks:int array;capacity:Z.t;packed:bool;old:int array;next:int array}
  type place = {storage:storage;fields:field array}
  type layout = {places:place array;bits:int;bounds:Z.t option array}

  val layout : check:(unit -> unit) -> Model.t -> Colored_capacity.P.event array ->
    Colored_capacity.Net.t -> layout
  val tokens : bool -> place -> int -> B.t array * Z.t
  val initialize : Model.t -> layout -> B.t
  val estimate_partitions : Model.t -> layout -> Colored_capacity.P.event array ->
    (int list * Z.t) array
  val partition : check:(unit -> unit) -> Model.t -> layout -> Colored_capacity.P.event ->
    int array -> B.VarsSet.t * int B.VarsMap.t * B.t

  val solve :
    ?admit:(bits:int -> partitions:Z.t -> unit) ->
    check:(unit -> unit) ->
    memory:int ->
    progress:(details:(string * ([> `Int of int | `String of string ] as 'a)) list -> string -> unit) ->
    on_bound:('b -> Z.t -> unit) ->
    known:('b * Z.t) list ->
    Model.t -> Colored_capacity.Net.t ->
    ('b * int list) list -> ('b * Z.t) list * (string * 'a) list

  val liveness :
    check:(unit -> unit) ->
    memory:int ->
    progress:(details:(string * ([> `Int of int | `String of string ] as 'a)) list -> string -> unit) ->
    Model.t -> Colored_capacity.Net.t -> string option * (string * 'a) list
end
