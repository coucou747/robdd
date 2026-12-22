module Make (Var : Intf.IndexedVariable) : sig
  include Intf.S with type var = Var.t

  (** Apply the process memory budget and the caller's deadline to Table walks
      for the duration of [run]. A heap that remains over budget after
      collection raises [Out_of_memory]. *)
  val with_budget : ?on_sample:(unit -> unit) -> ?memory_used:(unit -> int) -> memory:int -> check:(unit -> unit) -> (unit -> 'a) -> 'a
  val checkpoint : unit -> unit
  val with_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a

  (** Test whether the intersection is nonempty without allocating its BDD. *)
  val intersects : t -> t -> bool

  (** Abort a conjunction/projection at its work budget. No partial result is
      published and the active operation and memory checks remain in force. *)
  val and_exists_flip_bounded : work:int -> VarsSet.t -> var VarsMap.t -> t -> t -> t option
  val and_exists_bounded : work:int -> VarsSet.t -> t -> t -> t option

  (** Project several source predicates against the same root with shared
      recursive pair memos. Each result equals the corresponding [and_exists]. *)
  val and_exists_many : VarsSet.t -> t -> t array -> t array

  (** A work budget per source. Return the completed prefix, in input order. *)
  val and_exists_many_bounded : work:int -> VarsSet.t -> t -> t array -> t array

  (** [and_exists_assign vars a b assigned] computes the conjunction,
      existential projection and fixed output assignment in one traversal
      when [assigned] is a cube over quantified variables. *)
  val and_exists_assign : VarsSet.t -> t -> t -> t -> t

  (** Compute the same image, excluding the known target states in the
      projection itself when every quantified variable receives a constant. *)
  val and_exists_assign_except : VarsSet.t -> t -> t -> t -> t -> t

  (** Prepare a cofactor. Complementary roots share regular-node cache
      entries, with persistent reuse for identical remaining assignments. *)
  val restrict_constants : (var * bool) list -> t -> t

  (** Transfer a Boolean set to a widened, order-preserving layout. The
      mapping must cover the old support; extra target axes are fixed to
      zero in the same traversal, respecting shared and skipped suffixes. *)
  val rename_with_zeros : mapping:(var * var) list -> zeros:var list -> t -> t

  (** Widen several roots in one traversal with a shared suffix memo. *)
  val rename_with_zeros_many : ?on_root:(int -> t -> unit) -> mapping:(var * var) list -> zeros:var list -> t list -> t list

  (** Apply a local closure to the distinct suffixes at or below [level],
      preserving the higher prefix. Returns the result, closure calls and
      cache hits, or [None] if the suffix traversal must be abandoned. *)
  val close_below : level:int -> close:(check:(unit -> unit) -> t -> t) -> t -> (t * int * int) option

  (** Cache counters are cumulative over the lifetime of the manager. *)
  val statistics : unit -> (string * (string * int) list) list

  (** Runtime measurements from the active or most recent budget scope. *)
  val memory_statistics : unit -> (string * int) list
end
