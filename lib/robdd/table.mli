module Make (Var : Intf.IndexedVariable) : sig
  include Intf.S with type var = Var.t

  (** Apply the process memory budget and the caller's deadline to Table walks
      for the duration of [run]. A heap that remains over budget after
      collection raises [Out_of_memory]. *)
  val with_budget : ?on_sample:(unit -> unit) -> memory:int -> check:(unit -> unit) -> (unit -> 'a) -> 'a
  val checkpoint : unit -> unit
  val with_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a

  (** Cache counters are cumulative over the lifetime of the manager. *)
  val statistics : unit -> (string * (string * int) list) list

  (** Runtime measurements from the active or most recent budget scope. *)
  val memory_statistics : unit -> (string * int) list
end
