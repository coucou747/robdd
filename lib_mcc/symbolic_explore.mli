(** Reachability strategies, block checkpoints and checked loop powers. Timeouts are durations
    in seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Node limit for optional relation-shortcut construction. *)
      val shortcut_node_limit : int

      (** Work limit for optional relation-shortcut construction. *)
      val shortcut_work_limit : int

      (** Maximum work allowed for an optional block-power operation. *)
      val block_power_work_limit : int

      (** Run an optional shortcut attempt with its default resource handling. *)
      val default_shortcut_budget : (unit -> 'a option) -> 'a option

      (** Build optional checked relation powers under the supplied work budget. *)
      val relation_powers :
        check:(unit -> unit) ->
        and_exists_bounded:(work:int ->
                            B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        shortcut_budget:((unit -> B.t option) -> B.t option) ->
        variable_limit:int ->
        power_count:int ->
        union:bool ->
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).event list ->
        ((B.t -> B.t -> B.t option) * B.t list * int) option

      (** Construct loop shortcuts from the supplied checked representation. *)
      val make_loop_shortcuts :
        check:(unit -> unit) ->
        and_exists_bounded:(work:int ->
                            B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        ?shortcut_budget:((unit -> B.t option) -> B.t option) ->
        ?variable_limit:int ->
        Symbolic_model.Make(B).model ->
        ((B.t -> B.t -> B.t option) * B.t list * bool ref) list

      (** Serialize the model's existing exploration counters. *)
      val metrics_json :
        Symbolic_model.Make(B).model ->
        [> `Assoc of
             (string *
              [> `Assoc of
                   (string *
                    [> `Assoc of
                         (string * [> `Bool of bool | `Int of int ]) list
                     | `Bool of bool
                     | `Float of float
                     | `Int of int
                     | `List of
                         [> `Assoc of (string * Yojson.Safe.t) list ] list
                     | `Null
                     | `String of string ])
                   list
               | `Float of float
               | `Int of int
               | `List of
                   [> `Assoc of
                        (string *
                         [> `Int of int
                          | `List of [> `String of string ] list ])
                        list ]
                   list
               | `Null ])
             list ]

      (** Return the original transition identifiers belonging to each exploration block. *)
      val block_transition_ids :
        Symbolic_model.Make(B).model -> string list array

      (** Explore from the configured initial set, invoking progress callbacks during work.
          Overflow reports preserve original Petri coordinates. *)
      val explore :
        ?check:(unit -> unit) ->
        ?on_round:(int -> unit) ->
        ?on_states:(B.t -> unit) ->
        ?on_frontier:(B.t -> B.t -> unit) ->
        ?on_bound_exceeded:(Bound.witness -> unit) ->
        ?profile:Symbolic_image.Make(B).bfs_profile ->
        ?and_exists_bounded:(work:int ->
                             B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        ?resume:B.t ->
        ?resume_verified:bool ->
        ?resume_closed:(int * B.t) option array ->
        ?on_reached:(B.t -> unit) ->
        ?on_verified:(B.t -> unit) ->
        ?on_block_closed:(int -> string list -> int -> B.t -> unit) ->
        ?intersects:(B.t -> B.t -> bool) ->
        ?close_below:(level:int ->
                      close:(check:(unit -> unit) -> B.t -> B.t) ->
                      B.t -> (B.t * int * int) option) ->
        ?saturation_budget:((unit -> B.t option) -> B.t option) ->
        ?shortcut_budget:((unit -> B.t option) -> B.t option) ->
        ?shortcut_variable_limit:int ->
        Symbolic_model.Make(B).model -> B.t
    end
