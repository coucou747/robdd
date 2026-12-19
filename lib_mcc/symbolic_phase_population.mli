(** Private resumable closure and population operations. Contexts retain the caller's roots,
    counters and budget callbacks. Timeouts are durations in seconds; deadlines are absolute
    wall-clock times. A supplied [check] remains the caller's cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Transform packed or factored roots without dropping their retained counter values. *)
      val map_root :
        check:(unit -> unit) ->
        (check:(unit -> unit) -> B.t -> B.t) ->
        Symbolic_phase_types.Make(B).auxiliary_root ->
        Symbolic_phase_types.Make(B).auxiliary_root

      (** Translate an encoded counter by the exact amount, checking its representable range. *)
      val shift_bits :
        intersects:(B.t -> B.t -> bool) ->
        check:(unit -> unit) -> B.var list -> Z.t -> Z.t -> B.t -> B.t

      (** Translate a certified additive counter while preserving the other state coordinates. *)
      val shift :
        shift_bits:(check:'a -> int list -> Z.t -> 'b -> 'c -> 'd) ->
        check:'a ->
        Symbolic_phase_types.Make(B).additive_counter ->
        'b -> 'c -> 'd

      (** Split a factored root into exact additive-counter slices. *)
      val split :
        additive:Symbolic_phase_types.Make(B).additive_counter list ->
        additive_mask:B.VarsSet.t ->
        and_exists_many:(B.VarsSet.t -> B.t -> B.t array -> B.t array) ->
        variables:B.VarsSet.t ref ->
        check:(unit -> unit) -> B.t -> (Z.t list * B.t) list

      (** Encode one integer multiplicity in histogram bits. *)
      val histogram_value : B.var list -> int -> B.t

      (** Restore one distinguished member from a population encoding. *)
      val expand_member :
        histogram_value:(int list -> int -> B.t) ->
        shift_bits:(check:(unit -> unit) ->
                    int list -> Z.t -> Z.t -> B.t -> B.t) ->
        check:(unit -> unit) ->
        Symbolic_phase_types.Make(B).population_block ->
        Symbolic_phase_types.Make(B).population_member -> B.t -> B.t

      (** Restore the original members represented by one population block. *)
      val expand_block :
        expand_member:(check:'a ->
                       Symbolic_phase_types.Make(B).population_block ->
                       Symbolic_phase_types.Make(B).population_member ->
                       B.t -> B.t) ->
        check:'a ->
        B.t -> Symbolic_phase_types.Make(B).population_block -> B.t

      (** Restore the supplied population blocks in sequence. *)
      val expand_populations :
        expand_block:(check:'a -> 'b -> 'c -> 'b) ->
        check:'a -> 'c list -> 'b -> 'b

      (** Count original markings with exact population multiplicities. *)
      val weighted_count :
        and_exists_many:(B.VarsSet.t -> B.t -> 'a array -> B.t array) ->
        histogram_value:(int list -> int -> 'a) ->
        check:(unit -> unit) ->
        Symbolic_phase_types.Make(B).population_block list ->
        B.VarsSet.t -> B.t -> Z.t

      (** Construct groups from the supplied checked representation. *)
      val compile_groups :
        check:(unit -> unit) ->
        Symbolic_phase_types.Make(B).local_encoding ->
        ((int * 'a) list * int list) list -> (B.t * ('a * B.t) list) list

      (** Create a resumable certified closure job retaining its source and partial work. *)
      val start_job :
        additive:Symbolic_phase_types.Make(B).additive_counter list ->
        and_exists_many:('a -> B.t -> 'b array -> B.t array) ->
        can_factor:bool ->
        shift:(check:(unit -> unit) ->
               Symbolic_phase_types.Make(B).additive_counter ->
               Z.t -> B.t -> B.t) ->
        split:(check:'c -> B.t -> (Z.t list * B.t) list) ->
        check:'c ->
        factor:bool ->
        counters:Symbolic_phase_types.Make(B).additive_counter list ->
        mask:'a ->
        groups:('b * (Z.t list * B.t) list) list ->
        Symbolic_phase_types.Make(B).auxiliary_root ->
        Symbolic_phase_types.Make(B).closure_job

      (** Compare packed or factored roots without confusing their retained counter slices. *)
      val roots_equal :
        Symbolic_phase_types.Make(B).auxiliary_root ->
        Symbolic_phase_types.Make(B).auxiliary_root -> bool
      type ('a, 'b) population_context = {
  additive : Symbolic_phase_types.Make(B).additive_counter list;
  and_exists_many : B.VarsSet.t -> B.t -> B.t array -> B.t array;
  can_factor : bool;
  current_encoding : 'a -> Symbolic_phase_types.Make(B).local_encoding;
  existing_encoding : 'b -> 'a option;
  histogram_value : int list -> int -> B.t;
  intersects : B.t -> B.t -> bool;
  make_encoding : check:(unit -> unit) ->
  Symbolic_phase_types.Make(B).local_context ->
    Symbolic_phase_types.Make(B).local_certificate ->
      Symbolic_phase_types.Make(B).local_encoding;
  next_population_variable : int ref;
  persistent_population : bool;
  population_capacity_growths : int ref;
  population_memo_roots_peak : int ref;
  population_memory : (unit -> int) Lazy.t;
  population_memory_limit : int;
  population_memory_stops : int ref;
  population_table_peak : int ref;
  root : Symbolic_phase_types.Make(B).auxiliary_root ref;
  shared_orbits : int ref;
  shift : check:(unit -> unit) ->
  Symbolic_phase_types.Make(B).additive_counter -> Z.t -> B.t -> B.t;
  shift_bits : check:(unit -> unit) -> int list -> Z.t -> Z.t -> B.t -> B.t;
  split : check:(unit -> unit) -> B.t -> (Z.t list * B.t) list;
  symmetry_incomplete_orbits : int ref;
  variable_limit : int;
  variables : B.VarsSet.t ref;
}

(** Start a resumable population closure with the shared encoding context. Its job retains the
    input roots, memo tables and partial images until completion or abandonment. *)
val start_population : ('a, 'b) population_context -> check:(unit -> unit) ->
  ('b * Symbolic_phase_types.Make(B).local_context *
    Symbolic_phase_types.Make(B).local_certificate) list ->
    Symbolic_phase_types.Make(B).population_job

      (** Test whether a local certificate is eligible for population closure. *)
      val population_eligible :
        'a * Symbolic_phase_types.Make(B).local_context * 'b -> bool

      (** Check same population for the supplied representation. *)
      val same_population :
        population_eligible:('a *
                             Symbolic_phase_types.Make(B).local_context *
                             Symbolic_phase_types.Make(B).local_certificate ->
                             bool) ->
        'a * Symbolic_phase_types.Make(B).local_context *
        Symbolic_phase_types.Make(B).local_certificate ->
        'a * Symbolic_phase_types.Make(B).local_context *
        Symbolic_phase_types.Make(B).local_certificate -> bool
      type ('a, 'b, 'c, 'd) application_context = {
  application_seconds : float ref;
  commit_full : Symbolic_phase_types.Make(B).local_context ->
  Symbolic_phase_types.Make(B).local_certificate -> bool -> int -> unit;
  current_nodes : 'a option ref;
  diagrams : Symbolic_phase_types.Make(B).auxiliary_root -> 'b;
  existing_encoding : 'c -> 'd option;
  factored_ranges : 'c list ref;
  finish_pending : 'c -> unit;
  increments : int ref;
  install_checkpoint : Symbolic_phase_types.Make(B).auxiliary_root ->
  Symbolic_phase_types.Make(B).auxiliary_root -> unit;
  install_encoding : Symbolic_phase_types.Make(B).local_context ->
  Symbolic_phase_types.Make(B).local_encoding -> unit;
  measure_nodes : 'b -> 'a option;
  model : Symbolic_model.Make(B).model;
  next_population_variable : int ref;
  on_round : int -> unit;
  partial_jobs : int ref;
  peak_slices : int ref;
  persistent_groups : int ref;
  population_budget : (check:(unit -> unit) -> unit) -> bool;
  population_memory_stops : int ref;
  population_partial_fallbacks : int ref;
  population_partial_retained : int ref;
  population_resumes : int ref;
  population_retry_certificates : int ref;
  population_saved_bits : int ref;
  populations : Symbolic_phase_types.Make(B).population_block list ref;
  removed : int ref;
  renew_budget : [ `Proof | `Compaction of float | `Population of float * bool * int | `Application of float * bool ] -> unit;
  retained_images : int ref;
  root : Symbolic_phase_types.Make(B).auxiliary_root ref;
  seconds : float ref;
  start_population : check:(unit -> unit) ->
  ('c * Symbolic_phase_types.Make(B).local_context *
    Symbolic_phase_types.Make(B).local_certificate) list ->
    Symbolic_phase_types.Make(B).population_job;
  symmetry_attempts : int ref;
  symmetry_expired : int ref;
  symmetry_groups : int ref;
  symmetry_inconclusive : int ref;
  symmetry_members : int ref;
  symmetry_orbits : int ref;
  variables : B.VarsSet.t ref;
}

(** Apply a population job under the context's budget. Return its completion status; committed
    and beneficial partial roots remain in the shared context. *)
val try_population : ('a, 'b, 'c, 'd) application_context -> ('c * Symbolic_phase_types.Make(B).local_context *
  Symbolic_phase_types.Make(B).local_certificate) list ->
  [> `Applied  | `Failed  | `Partial  | `Skipped ]
    end
