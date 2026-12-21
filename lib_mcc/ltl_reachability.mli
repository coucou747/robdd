(** Retain forward exploration work between temporal passes. One instance is
    tied to one prepared model through its [run] closure. Partial roots are
    reachable underapproximations; only [Complete] certifies a closed set. *)
module Make (B : Robdds.Intf.S) : sig
  type checkpoint = { reached : B.t; closed : (int * B.t) option array }
  type t
  type outcome = Pending | Complete of B.t | Disabled
  type counters = { slices : int; resumes : int; seconds : float }

  val create : initial:B.t -> blocks:int ->
    run:(check:(unit -> unit) -> checkpoint:checkpoint ->
      on_reached:(B.t -> unit) -> on_closed:(int -> int -> B.t -> unit) -> B.t) -> t

  (** Discard retained work when memory is needed for temporal verification. *)
  val disable : t -> unit
  val counters : t -> counters

  (** A local timeout preserves committed roots and block watermarks. Memory
      exhaustion releases them and disables this optional exploration. The
      caller's [check] remains authoritative for cancellation. *)
  val slice : check:(unit -> unit) -> seconds:float -> memory:int ->
    reclaim:(unit -> unit) -> t -> outcome
end
