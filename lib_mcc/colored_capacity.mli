(** Certified capacities for colored places and their aggregate net. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Model = Colored_pnml.Model
module P = Colored_pnml.Parametric
module Net = Petri_reduction.Net

(** Return the retained exact token totals. *)
val totals :
  check:(unit -> unit) ->
  Petri_reduction.Net.t -> Petri_reduction.Invariants.vector array

(** Return per-place limits; certification data distinguishes proved limits from exploration
    bounds. *)
val bounds :
  check:(unit -> unit) -> Z.t array -> Z.t array -> Z.t option array -> unit

(** Return the shared global relation or aggregate limits. *)
val global : check:(unit -> unit) -> Net.t -> Z.t option array

(** Return transition aliases retained by the checked transformation. *)
val aliases : Colored_pnml.Model.t -> Model.event -> int -> int

(** Project the representation onto the supplied support. *)
val project :
  check:(unit -> unit) ->
  Colored_pnml.Model.t -> P.event array -> Z.t option array
