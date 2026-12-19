(** Certified additive bounds for predicates on independent components. Timeouts are durations
    in seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** An exact product of independent reachable sets. Each component exports tuples, so two sums
    that read the same component stay correlated. *)
val decide :
  check:(unit -> unit) ->
  deadline:float ->
  place:(string -> 'a) ->
  owner:('a -> int) ->
  summarize:(check:(unit -> unit) ->
             int -> ('a * Z.t) list array -> Z.t array list option) ->
  Property.formula -> bool option

(** Compute tuples using the checked additive reachability representation. *)
val tuples :
  check:(unit -> unit) ->
  terms:('a * Z.t) list array ->
  tokens:('b -> 'a -> Z.t) ->
  initial:'b ->
  successors:('b -> ('b -> unit) -> unit) -> Z.t array list option
