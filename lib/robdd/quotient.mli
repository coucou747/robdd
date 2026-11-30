type strategy = Uncanonicalized | Transition | Project | Filter

val strategies : string list
val of_string : string -> strategy
val to_string : strategy -> string
val copies : strategy -> int

module Make (B : Intf.S) : sig
  type t

  type stats = private {
    mutable relation_seconds : float;
    mutable transition_seconds : float;
    mutable raw_transition_seconds : float;
    mutable expansion_seconds : float;
  }

  type arc = private {
    before : B.t -> B.t;
    after : B.t -> B.t;
  }

  val create :
    variables:(int -> B.var list) ->
    domain:B.t ->
    observations:B.t array ->
    images:B.t array list ->
    prefer_true:bool array -> t

  val variables : t -> int -> B.var list
  val canonical : t -> B.t
  val stats : t -> stats
  val record_relation_time : t -> started:float -> unit

  val rename : (int -> B.var list) -> int -> int -> B.t -> B.t
  val is_canonical : t -> int -> B.t
  val canonicalize : t -> B.t -> B.t
  val expand : t -> B.t -> B.t
  val arc : strategy -> source:t -> target:t -> relation:B.t Lazy.t -> arc
end
