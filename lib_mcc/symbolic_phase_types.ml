exception Inconclusive
exception Population_memory

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  type phase_transfer = {
    quotient_root:B.t;
    quotient_key:int list list;
    expand_quotient:B.t -> B.t;
  }

  type phase_closure = {
    compact_root:B.t;
    compact_vars:int list;
    restore:unit -> B.t;
    translate:B.t -> B.t;
    count_states:unit -> Z.t;
    count_where:B.t -> Z.t;
    intersects_where:B.t -> bool;
    transfer_quotient:reads:B.t list -> writes:VarsSet.t -> (B.t -> B.t) -> phase_transfer option;
    auxiliary_details:(string * Yojson.Safe.t) list;
  }

  type additive_counter = { place:int; bits:int list; cap:Z.t; counter:Reduction.counter }
  type local_certificate = {
    class_id:int;
    patterns:bool list array;
    edges:(int * Z.t list) list array;
    closures:((int * Z.t list) list * int list) list;
    terminal:int;
    pruned:int;
    complexity:int;
    mutable application_cost:float option;
    mutable application_gain:float option;
  }
  type local_signature = {
    writes:int list;
    increment:Z.t list;
    predicates:B.t list;
  }
  type local_context = {
    support:VarsSet.t;
    local_vars:int list;
    independent:bool;
    private_support:VarsSet.t;
    counters:additive_counter list;
    events:(event * Z.t list) list;
    seed:B.t;
  }
  type auxiliary_root =
    | Packed of B.t
    | Factored of (Z.t list * B.t) list

  type local_encoding = {
    original_patterns:B.t array;
    local_patterns:B.t array;
    local_mask:VarsSet.t;
    target_vars:int list;
    recoding:((B.t -> B.t) * (B.t -> B.t)) option;
    encode_seed:(check:(unit -> unit) -> B.t -> B.t) option;
  }

  type population_member = {
    member_original:VarsSet.t;
    member_encoded:VarsSet.t;
    member_patterns:B.t array;
  }

  type population_block = {
    population_id:int;
    histogram:int list array;
    histogram_mask:VarsSet.t;
    population_members:population_member list;
  }

  type closure_job = {
    advance:check:(unit -> unit) -> unit;
    partial:unit -> auxiliary_root;
    finished:unit -> bool;
    committed:unit -> int;
    increment_cases:int;
  }

  type population_job = {
    population_advance:check:(unit -> unit) -> unit;
    population_finished:unit -> bool;
    population_result:unit -> auxiliary_root;
    population_encodings:local_encoding array;
    population_block:population_block option;
    population_partial:bool;
    population_cases:unit -> int;
    population_orbits:unit -> int;
    population_progress:unit -> int;
  }

  (* A complete graph of the projection of a phase component is a local
     reachability certificate. Its vertices are dense codes for reachable
     combinations of fields. Since every read and write of the component
     lies in the projection, its closure acts independently of the values
     outside the projection. Keep those values correlated with each entry
     code when applying the closure to the full phase seed. *)
  exception Inconclusive = Inconclusive
  exception Population_memory = Population_memory
end
