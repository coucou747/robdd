(** Checked deadlock proofs and replayable concrete deadlock traces. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type upper_bound = { tokens : Z.t; transition : string option; }
type t =
    Always_enabled of string
  | Invariant_unsatisfiable
  | State_equation_unsatisfiable
  | Invariant_cover of { constant : Z.t; terms : (int * Z.t) list;
      bounds : (int * upper_bound) list; lower : Z.t option;
      upper : Z.t option;
    }
type forced_prefix =
    Terminal_prefix of string list
  | Repeating_prefix of string list * int
  | Prefix_suffix of string list * Petri.t

(** Recognize a forced concrete prefix ending in a deadlock or a checked cycle. *)
val forced_prefix :
  check:(unit -> unit) -> Petri.t -> forced_prefix option

(** A token can be drained into terminal places if one transition consuming only that token
    produces tokens that can themselves be drained. The reverse worklist chooses acyclic
    derivations even in a cyclic net. *)
val drain_tokens :
  check:(unit -> unit) ->
  Petri.t -> (string list * Z.t array list) option

(** In a unit-coefficient invariant, including a place on one side of an effect forces inclusion
    of the opposite place if that side is a singleton. Close each initially marked seed
    under these implications, then check exact conservation on every incident transition. *)
val unit_invariant_cover :
  check:(unit -> unit) ->
  Petri.t -> [> `Assoc of (string * Yojson.Safe.t) list ] option

(** Attempt the module's certified proof procedure; publish only established conclusions. *)
val prove :
  check:(unit -> unit) -> Petri.t -> Reduction.t -> t option

(** Check the certificate for with constraints before reporting a result. *)
val prove_with_constraints :
  check:(unit -> unit) ->
  timeout:float -> Petri.t -> Reduction.t -> t option

(** Compute search state equation using the checked deadlock proof representation. *)
val search_state_equation :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Reduction.t -> t option * (string list * Z.t array list) option

(** Serialize the supplied value as diagnostic JSON without writing a file. *)
val to_json :
  Petri.t ->
  t ->
  [> `Assoc of
       (string *
        [> `Assoc of
             (string *
              [> `List of
                   [> `Assoc of (string * [> `String of string ]) list ] list
               | `String of string ])
             list
         | `List of
             [> `Assoc of (string * [> `Null | `String of string ]) list ]
             list
         | `Null
         | `String of string ])
       list ]
