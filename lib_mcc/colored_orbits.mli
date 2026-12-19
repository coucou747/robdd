(** Orbits and certified renamings of colored coordinates. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

type swap = {
  sort : string;
  places : (int * (int -> int)) list;
  variables : (int * (int -> int)) list;
}
exception Exhausted

(** Recognize the module's structural pattern and validate its required certificates. *)
val detect : check:(unit -> unit) -> Colored_pnml.Model.t -> swap list

(** Canonicalize the supplied value under the checked equivalence. *)
val normalize :
  check:(unit -> unit) ->
  swap list ->
  Colored_pnml.Simulation.marking -> Colored_pnml.Simulation.marking

(** Even a partial normal form lies in the same certified orbit. Every representative still
    enumerates all successor orbits, and these queries observe only total tokens across the
    colors of each place. *)
val upper_bounds :
  check:(unit -> unit) ->
  deadline:float ->
  progress:(details:(string *
                     [> `Int of int | `List of [> `String of String.t ] list
                     ])
                    list ->
            string -> unit) ->
  Colored_pnml.Model.t -> ('a * string list) list -> ('a * Z.t) list option
