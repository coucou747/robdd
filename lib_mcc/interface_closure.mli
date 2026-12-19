(** Private diagram operations, interface slices and local closure images. *)

(** Compute the union of the supplied support sets or diagrams. *)
val union :
  intern:(int ->
          (int * Interface_diagram_types.diagram) list ->
          Interface_diagram_types.diagram) ->
  memoization:Interface_diagram_types.memoization ->
  union_cache:(int * int, Interface_diagram_types.diagram) Hashtbl.t ->
  Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram

(** Compute the exact difference of two diagrams in the same encoding. *)
val diff :
  diff_cache:(int * int, Interface_diagram_types.diagram) Hashtbl.t ->
  empty:Interface_diagram_types.diagram ->
  intern:(int ->
          (int * Interface_diagram_types.diagram) list ->
          Interface_diagram_types.diagram) ->
  memoization:Interface_diagram_types.memoization ->
  Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram

(** Insert a label into a tuple diagram while retaining canonical order. *)
val insert :
  empty:Interface_diagram_types.diagram ->
  insertion_cache:(int * int * int, Interface_diagram_types.diagram)
                  Hashtbl.t ->
  intern:(int ->
          (int * Interface_diagram_types.diagram) list ->
          Interface_diagram_types.diagram) ->
  memoization:Interface_diagram_types.memoization ->
  int ->
  int ->
  Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram

(** Insert a label multiplicity into a histogram diagram. *)
val insert_count :
  encode:(int -> int -> int) ->
  histogram_insertions:(int * int * int * int,
                        Interface_diagram_types.diagram)
                       Hashtbl.t ->
  intern:(int ->
          (int * Interface_diagram_types.diagram) list ->
          Interface_diagram_types.diagram) ->
  radix:int ->
  memoization:Interface_diagram_types.memoization ->
  int ->
  int ->
  int ->
  Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram

(** Insert a tuple or histogram edge according to the active encoding. *)
val insert_edge :
  empty:'a ->
  histogram:bool array ->
  insert:('b -> 'c -> Interface_diagram_types.diagram -> 'a) ->
  insert_count:('b ->
                'c -> int -> Interface_diagram_types.diagram -> 'a) ->
  'b -> 'c -> int -> Interface_diagram_types.diagram -> 'a

(** Evaluate each shared-interface slice, reusing checked symmetric slices. *)
val by_interface :
  add:(Interface_plan.Int_map.key ->
       Interface_diagram_types.diagram ->
       Interface_diagram_types.diagram
       Interface_plan.Int_map.t ->
       Interface_diagram_types.diagram
       Interface_plan.Int_map.t) ->
  canonical:(Interface_plan.Int_map.key ->
             Interface_plan.Int_map.key *
             (Interface_diagram_types.diagram ->
              Interface_diagram_types.diagram)) ->
  canonicalized_outputs:int ref ->
  diff:(Interface_diagram_types.diagram ->
        Interface_diagram_types.diagram ->
        Interface_diagram_types.diagram) ->
  empty:Interface_diagram_types.diagram ->
  intern:(int ->
          (Interface_plan.Int_map.key *
           Interface_diagram_types.diagram)
          list -> 'a) ->
  plan:Interface_plan.plan ->
  renamings:((Interface_plan.Int_map.key ->
              Interface_plan.Int_map.key) *
             (Interface_diagram_types.diagram ->
              Interface_diagram_types.diagram))
            list ->
  reused_slices:int ref ->
  stabilizer:(Interface_plan.Int_map.key ->
              (Interface_diagram_types.diagram ->
               Interface_diagram_types.diagram)
              list) ->
  tick:(unit -> unit) ->
  union:(Interface_diagram_types.diagram ->
         Interface_diagram_types.diagram ->
         Interface_diagram_types.diagram) ->
  ?reached:Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram ->
  (Interface_plan.Int_map.key ->
   Interface_diagram_types.diagram ->
   Interface_diagram_types.diagram Interface_plan.Int_map.t) ->
  'a

(** Select and cache the applicable actions for a shared-interface marking. *)
val image_actions :
  action_profiles:(bool * int list,
                   ('a option * 'b list *
                    Interface_diagram_types.relation)
                   list)
                  Hashtbl.t ->
  action_profiles_built:int ref ->
  action_profiles_reused:int ref ->
  classes_by_level:'a option array ->
  guard_slots:(Z.t * int) list array ->
  guards:(Interface_plan.marking *
          (int * 'b list * Interface_diagram_types.relation) list)
         array ->
  relation:(Interface_plan.firing list ->
            Interface_diagram_types.relation) ->
  tick:(unit -> unit) ->
  unguarded:int list ref ->
  local_steps:bool ->
  (int * Z.t) list ->
  ('a option * 'b list * Interface_diagram_types.relation) list

(** Report current and completed local closure work. *)
val closure_profile :
  active_closure:(int * float) option ref ->
  closure_costs:Interface_diagram_types.closure_cost array ->
  plan:Interface_plan.plan ->
  unit ->
  [> `Assoc of (string * [> `Float of float | `Int of int ]) list ] list

(** Memoize concrete local reachability under the supplied relations. *)
val closure :
  active_closure:(int * float) option ref ->
  closure_costs:Interface_diagram_types.closure_cost array ->
  local_closures:(int list, int -> int -> int list) Hashtbl.t ->
  memoization:Interface_diagram_types.memoization ->
  targets:(Interface_diagram_types.relation -> int -> int list) ->
  tick:(unit -> unit) ->
  Interface_diagram_types.relation list -> int -> int -> int list

(** Close the current interface slices under enabled local actions. *)
val saturate :
  by_interface:(?reached:Interface_diagram_types.diagram ->
                Interface_diagram_types.diagram ->
                (int ->
                 Interface_diagram_types.diagram ->
                 Interface_diagram_types.diagram
                 Interface_plan.Int_map.t) ->
                Interface_diagram_types.diagram) ->
  closure:(Interface_diagram_types.relation list ->
           int -> 'a -> 'b list) ->
  empty:Interface_diagram_types.diagram ->
  ends:'c array ->
  get:(Interface_plan.Int_map.key -> (int * Z.t) list) ->
  insert_edge:('c ->
               'b ->
               int ->
               Interface_diagram_types.diagram ->
               Interface_diagram_types.diagram) ->
  intern:(int ->
          (int * Interface_diagram_types.diagram) list ->
          Interface_diagram_types.diagram) ->
  last:int ->
  local_actions:(Interface_plan.firing *
                 Interface_diagram_types.relation)
                list array ->
  memoization:Interface_diagram_types.memoization ->
  plan:Interface_plan.plan ->
  profiles:(int list list, int * (int -> 'a -> 'b list) option array)
           Hashtbl.t ->
  shared_profiles:(Interface_plan.Int_map.key,
                   int * (int -> 'a -> 'b list) option array)
                  Hashtbl.t ->
  terminal:Interface_diagram_types.diagram ->
  union:(Interface_diagram_types.diagram ->
         Interface_diagram_types.diagram ->
         Interface_diagram_types.diagram) ->
  unpack:(int -> int -> 'a * int) ->
  Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram

(** Compute successors using the supplied event or interface representation. *)
val image :
  add:(int ->
       Interface_diagram_types.diagram ->
       Interface_diagram_types.diagram
       Interface_plan.Int_map.t ->
       Interface_diagram_types.diagram
       Interface_plan.Int_map.t) ->
  by_interface:(?reached:Interface_diagram_types.diagram ->
                Interface_diagram_types.diagram ->
                (int ->
                 Interface_diagram_types.diagram ->
                 Interface_diagram_types.diagram
                 Interface_plan.Int_map.t) ->
                Interface_diagram_types.diagram) ->
  column_values:((int * Z.t) list ->
                 Interface_plan.resource_family -> 'a array) ->
  empty:Interface_diagram_types.diagram ->
  encode:(int -> int -> int) ->
  get:(int -> (int * Z.t) list) ->
  histogram:bool array ->
  image_actions:(local_steps:'b ->
                 (int * Z.t) list ->
                 (Interface_plan.block_class option *
                  (int * Z.t) list * Interface_diagram_types.relation)
                 list) ->
  insert:(int -> int -> Interface_diagram_types.diagram -> 'c) ->
  insert_count:(int ->
                int -> int -> Interface_diagram_types.diagram -> 'c) ->
  intern:(int ->
          (int * Interface_diagram_types.diagram) list ->
          Interface_diagram_types.diagram) ->
  memoization:Interface_diagram_types.memoization ->
  plan:Interface_plan.plan ->
  skipped_outputs:int ref ->
  targets:(Interface_diagram_types.relation -> int -> int list) ->
  tick:(unit -> unit) ->
  union:(Interface_diagram_types.diagram ->
         'c -> Interface_diagram_types.diagram) ->
  unpack:(int -> int -> int * int) ->
  value:((int * Z.t) list -> int) ->
  local_steps:'b ->
  reached:Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram ->
  Interface_diagram_types.diagram
