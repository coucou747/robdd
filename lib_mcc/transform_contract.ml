type guarantee =
  | Exact_bisimulation
  | Exact_transition_relation
  | Exact_reachable_markings
  | Stuttering_equivalence
  | Reachability_equivalence of string list
  | Over_approximation
  | Under_approximation
  | Formula_specific of string list

type t = {
  name : string;
  guarantee : guarantee;
  reconstruction : Yojson.Safe.t;
  provenance : string list;
  before : (string * int) list;
  after : (string * int) list;
}

let make ~name ~guarantee ?(reconstruction=`Null) ?(provenance=[])
    ?(before=[]) ?(after=[]) () =
  {name;guarantee;reconstruction;provenance;before;after}

let guarantee_name = function
  | Exact_bisimulation -> "exact-bisimulation"
  | Exact_transition_relation -> "exact-transition-relation"
  | Exact_reachable_markings -> "exact-reachable-markings"
  | Stuttering_equivalence -> "stuttering-equivalence"
  | Reachability_equivalence _ -> "reachability-equivalence"
  | Over_approximation -> "over-approximation"
  | Under_approximation -> "under-approximation"
  | Formula_specific _ -> "formula-specific"

let to_json result =
  let counts fields = `Assoc (List.map (fun (key,value)->key,`Int value) fields) in
  let guarantee_fields = match result.guarantee with
    | Reachability_equivalence places -> ["observable_places",`List(List.map(fun p->`String p)places)]
    | Formula_specific formulas -> ["formulas",`List(List.map(fun p->`String p)formulas)]
    | _ -> [] in
  `Assoc ["name",`String result.name;"guarantee",`String(guarantee_name result.guarantee);
    "guarantee_details",`Assoc guarantee_fields;"reconstruction",result.reconstruction;
    "provenance",`List(List.map(fun x->`String x)result.provenance);
    "before",counts result.before;"after",counts result.after]
