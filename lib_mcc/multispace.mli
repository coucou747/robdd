type plan

val required_variables : plan -> int
val diagnostics : plan -> (string * Yojson.Safe.t) list

val prepare :
  check:(unit -> unit) -> Petri.t -> Config.t -> Symbolic.plan ->
  (plan, Yojson.Safe.t) result

module Make (B : Robdds.Intf.S with type var = int) : sig
  type solution

  val solve :
    check:(unit -> unit) -> progress:(string -> unit) ->
    backend:Config.backend -> plan -> solution

  val count : solution -> Z.t
  val state_space_metrics : check:(unit -> unit) -> solution -> Z.t * Z.t * Z.t
  val timings : solution -> (string * Yojson.Safe.t) list

  val iter : solution -> (Z.t array -> unit) -> unit
  val witness :
    check:(unit -> unit) -> solution -> Z.t array ->
    (string list * Z.t array list) option
end
