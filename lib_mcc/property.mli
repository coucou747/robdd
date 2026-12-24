(** Property ASTs, concrete semantics and symbolic CTL evaluation. AST constructors remain
    public. Timeouts are durations in seconds; deadlines are absolute wall-clock times. A
    supplied [check] remains the caller's cancellation hook. *)

type integer =
    Constant of Z.t
  | Tokens of string list
  | Sum of integer list
  | Product of integer list
  | Difference of integer * integer
type formula =
    True
  | False
  | Deadlock
  | Fireable of string list
  | Le of integer * integer
  | Neg of formula
  | And of formula list
  | Or of formula list
  | EX of formula
  | AX of formula
  | EF of formula
  | AF of formula
  | EG of formula
  | AG of formula
  | EU of formula * formula
  | AU of formula * formula
type t = { id : string; formula : formula; }

(** Return per-place limits; certification data distinguishes proved limits from exploration
    bounds. *)
val bounds : string -> (string * string list) list

(** Return an XML element's children, or an empty list for text. *)
val children : Xml.t -> Xml.t list

(** Extract the unique operand of a unary syntax node. *)
val unary : Xml.t -> Xml.t

(** Extract the two operands of a binary syntax node; reject malformed arity. *)
val binary : Xml.t -> Xml.t * Xml.t

(** Parse an integer-expression syntax node into the property AST. *)
val integer : Xml.t -> integer

(** Read and parse the supplied input file; I/O and validation failures propagate. *)
val load : string -> t list

(** Load and validate the LTL property syntax from a file. *)
val load_ltl : string -> t list

(** Evaluate a property integer expression with a caller-supplied token lookup. *)
val eval_integer_with : (string list -> Z.t) -> integer -> Z.t

(** Evaluate a property integer expression on an original marking. *)
val eval_integer : Petri.t -> Z.t array -> integer -> Z.t

(** Evaluate a property atom against an original marking. *)
val atom : Petri.t -> Z.t array -> formula -> bool

(** Whether the formula depends only on the current marking. *)
val marking_predicate : formula -> bool

(** Compile the marking predicate for a fireability examination. *)
val fireability_predicate : formula -> bool

(** Compute reachability witness using the checked property representation. *)
val reachability_witness :
  (formula -> bool) -> formula -> (formula * bool) option

(** Extract a concrete witness obligation from a fireability formula. *)
val fireability_witness : formula -> (formula * bool) option

(** Compile the marking predicate for a cardinality examination. *)
val cardinality_predicate : formula -> bool

(** Extract a concrete witness obligation from a cardinality formula. *)
val cardinality_witness : formula -> (formula * bool) option

(** Build a checked lookup from original place identifiers to indices. *)
val place_lookup : Petri.t -> string -> int

(** Build a checked lookup from original transition identifiers to transitions. *)
val transition_lookup : Petri.t -> string -> Petri.transition

(** Compile a marking predicate with caller-supplied lookup operations. *)
val concrete_predicate_with :
  tokens:('a -> string list -> Z.t) ->
  fireable:(string list -> 'a -> bool) -> formula -> 'a -> bool

(** Compile a formula that depends only on the current marking into a concrete evaluator. *)
val concrete_predicate :
  ?check:(unit -> unit) -> Petri.t -> formula -> Z.t array -> bool

(** Extract the place groups observed by a StableMarking request. *)
val stable_marking_groups :
  check:(unit -> unit) ->
  Petri.t -> formula option -> int list list option

(** Normalize a comparison to left - right <= 0. This also cancels repeated places before
    consulting their storage representation. *)
val linear :
  check:(unit -> unit) ->
  (string -> 'a) -> integer -> integer -> (Z.t * ('a * Z.t) list) option

(** Compute ordering comparisons using the checked property representation. *)
val ordering_comparisons :
  check:(unit -> unit) ->
  Petri.t ->
  formula list -> Reduction.t -> (int list * int) list

(** Translate integral marking predicates into the real relaxation of the state equation. Negate
    complete atoms only; unsupported goals are skipped. *)
val state_equation_goals :
  check:(unit -> unit) -> Petri.t -> formula -> string option

(** Translate only marking predicates. A missing translation discards the entire constraint,
    including when it sits below a negation. *)
val marking_constraint :
  check:(unit -> unit) ->
  Petri.t -> formula -> Symbolic.marking_constraint option

(** Simplify CTL formulas without changing their semantics on the certified domain. *)
val simplify_ctl :
  ?impossible_ag:(formula -> bool) ->
  ?known:(formula -> bool option) ->
  ?eventually_everywhere:(formula -> bool) ->
  ?canonical_fireability:bool ->
  check:(unit -> unit) -> (formula -> formula) -> formula -> formula

(** Prove an existential path from every reachable marking by checking a superset of its
    projections. A retained firing reads its entire guard inside the projection, so each
    local path lifts from any matching marking. *)
val projected_eventuality :
  check:(unit -> unit) ->
  Petri.t ->
  limits:(int -> Z.t option) ->
  laws:Marking_facts.sum list -> formula -> bool

(** These inequalities hold at every marking reachable from the original initial marking. They
    need not hold on the entire BDD encoding domain. *)
val simplify_reachable :
  ?ctl:bool ->
  ?certify_monotone:bool ->
  ?additional_sums:(int array * Z.t) list ->
  check:(unit -> unit) ->
  Petri.t -> Reduction.t -> formula -> formula

(** Under the solver's CTL semantics, next is existentially false and universally vacuous at a
    deadlock. All other temporal tests reduce to their current-state obligation there. *)
val at_deadlock : formula -> formula
module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig
      
      type summand = { maximum : Z.t; bits : B.t array Lazy.t; }

      (** Compute group summand using the checked property representation. *)
      val group_summand :
        Symbolic.Make(B).model ->
        Reduction.group -> (int * Z.t) list -> Z.t * summand

      (** Compute place summand using the checked property representation. *)
      val place_summand : Symbolic.Make(B).model -> int -> Z.t -> Z.t * summand

      (** Return the retained certified upper bounds. *)
      val upper_bounds :
        ?on_result:('a -> Z.t -> unit) ->
        check:(unit -> unit) ->
        Symbolic.Make(B).model -> B.t -> ('a * string list) list -> ('a * Z.t) list

      (** Evaluate the requested formula on the supplied reachable domain. *)
      val evaluate :
        ?events:Symbolic.Make(B).event array ->
        check:(unit -> unit) -> Symbolic.Make(B).model -> B.t -> formula -> B.t

      (** The set passed here is the full reachable set from the initial marking. One
          intersection decides top-level eventuality and invariance there. *)
      val holds_initial :
        check:(unit -> unit) -> Symbolic.Make(B).model -> B.t -> formula -> bool

      (** Check all AG EF fireability targets over a complete reachable set. *)
      val all_liveness_targets :
        check:(unit -> unit) ->
        Symbolic.Make(B).model -> B.t -> string list list -> bool
      type domain_cache = {
        model : Symbolic.Make(B).model;
        sets : (formula, B.t) Hashtbl.t;
        preimages :
          (formula, B.t option * B.t * Symbolic.Make(B).preimage_progress) Hashtbl.t;
        fixedpoints : (formula, int * B.t) Hashtbl.t;
        mutable hits : int;
      }

      (** Allocate a fresh cache for property-domain computations. *)
      val create_domain_cache : Symbolic.Make(B).model -> domain_cache

      (** Release cached property-domain results. *)
      val clear_domain_cache : domain_cache -> unit

      (** Number of domain results reused from the cache. *)
      val domain_cache_hits : domain_cache -> int

      (** Compute holds initial from domain using the checked property representation. *)
      val holds_initial_from_domain :
        ?cache:domain_cache ->
        ?and_exists_bounded:(work:int ->
                             B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        ?on_fixedpoint:(string -> int -> string -> unit) ->
        check:(unit -> unit) -> Symbolic.Make(B).model -> formula -> bool

      (** CEGAR over an under-approximation made only of concrete transitions. Positive answers
          are therefore witnessed by real executions. A negative answer is returned only
          after the backwards dependency cone is closed. *)
      type coi_cache
      val create_coi_cache : Symbolic.Make(B).model -> coi_cache
      val clear_coi_cache : coi_cache -> unit

      (** Retain completed fixed-point iterations and an interrupted preimage
          in [cache]. A cache belongs to one symbolic model. *)
      val holds_initial_coi :
        ?cache:coi_cache ->
        check:(unit -> unit) ->
        Symbolic.Make(B).model ->
        formula ->
        (bool *
         [> `Assoc of
              (string * [> `Bool of bool | `Int of int | `String of string ])
              list ])
        option
    end

(** Build an identifier and formula validator for the original net. *)
val validator : Petri.t -> formula -> unit

(** Reject unsupported or inconsistent configuration values with [Status.Error]. *)
val validate : Petri.t -> formula -> unit

(** Pointwise fixation is conservative for sums and disjunctions, but works for every formula
    and for both P/T and unfolded properties. A named transition is fixed by fixing the
    endpoints of its incidence. *)
val observed_places :
  check:(unit -> unit) ->
  ?properties:string ->
  ?generic_formula:formula -> Petri.t -> string -> bool array
