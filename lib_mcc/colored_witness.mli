(** Search for and replay concrete colored witnesses. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

type score = (Z.t * Z.t) option

(** Compute compare score using the checked colored witness representation. *)
val compare_score : (Z.t * Z.t) option -> (Z.t * Z.t) option -> int

(** Compute scores using the checked colored witness representation. *)
val scores :
  check:(unit -> unit) ->
  Colored_slots.plan ->
  Property.formula ->
  Colored_slots.marking -> (Z.t * Z.t) option
type node = {
  marking : Colored_slots.marking;
  score : score;
  depth : int;
  order : int;
}
module Pending :
  sig
    type t
    val create : unit -> t
    val length : t -> int
    val is_empty : t -> bool
    val add : t -> node -> unit
    
    val min_elt : t -> node option
    
    val pop_min : t -> node option
    
    val clear : t -> unit
    val copy : t -> t
    
    val of_list : node list -> t

  end

(** Search under the supplied resource checks without treating incomplete work as a proof. *)
val search :
  check:(unit -> unit) ->
  deadline:float ->
  memory:int ->
  ?symmetry:Colored_slots.Symmetry.t ->
  score:(Colored_slots.marking -> score) ->
  observe:(int -> Colored_slots.marking -> unit) ->
  is_open:(unit -> bool) -> Colored_slots.plan -> int
