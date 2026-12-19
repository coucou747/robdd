(** Independent symbolic spaces joined through checked mode transfers. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type plan

(** Return the coordinate capacity required by this layout or model, including its scratch
    coordinates. *)
val required_variables : plan -> int

(** Return diagnostic fields describing the supplied plan or result. *)
val diagnostics : plan -> (string * Yojson.Safe.t) list

(** Build the module's checked plan from the supplied model and options. *)
val prepare :
  check:(unit -> unit) -> Petri.t -> Config.t -> Symbolic.plan ->
  (plan, Yojson.Safe.t) result

module Make (B : Robdds.Intf.S with type var = int) : sig
  type solution

  (** Execute this module's solving stage using the supplied model, context and callbacks. *)
  val solve :
    check:(unit -> unit) -> progress:(string -> unit) ->
    backend:Config.backend -> plan -> solution

  (** Count the represented states using the representation's exact interpretation. *)
  val count : solution -> Z.t

  (** Compute exact transition and token maxima for the represented reachable space. *)
  val state_space_metrics : check:(unit -> unit) -> solution -> Z.t * Z.t * Z.t

  (** Return completed stage timings in seconds. *)
  val timings : solution -> (string * Yojson.Safe.t) list

  (** Visit the represented values through the callback. *)
  val iter : solution -> (Z.t array -> unit) -> unit

  (** Reconstruct a firing path and original markings; [None] means no path was reconstructed
      under the supplied conditions. *)
  val witness :
    check:(unit -> unit) -> solution -> Z.t array ->
    (string list * Z.t array list) option
end
