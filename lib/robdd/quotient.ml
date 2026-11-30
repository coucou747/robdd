type strategy = Uncanonicalized | Transition | Project | Filter
let strategies = ["none";"transition";"project";"filter"]
let of_string = function
  | "none" -> Uncanonicalized | "transition" -> Transition
  | "project" -> Project | "filter" -> Filter
  | _ -> invalid_arg "canonisation : none, transition, project ou filter"
let to_string = function Uncanonicalized->"none" | Transition->"transition" | Project->"project" | Filter->"filter"
let copies = function Uncanonicalized->2 | _->3

module Make (B : Intf.S) = struct
  open B
  let all = function []->t | xs->conj xs
  let any = function []->f | xs->disj xs
  let equivalence a b = not' ((a &&& not' b) ||| (not' a &&& b))
  type stats = { mutable relation_seconds:float; mutable transition_seconds:float; mutable raw_transition_seconds:float; mutable expansion_seconds:float }
  type t = {
    variables:int -> var list;
    canonical:B.t;
    relation:B.t Lazy.t;
    stats:stats;
    expanded:(B.t,B.t) Hashtbl.t;
  }
  let variables c = c.variables
  let canonical c = c.canonical
  let stats c = c.stats
  let record_relation_time c ~started =
    c.stats.relation_seconds <- c.stats.relation_seconds +. Unix.gettimeofday () -. started

  let renaming variables source target =
    VarsMap.from_list (List.combine (variables source) (variables target))
  let rename variables source target value =
    if source=target then value else
    rename_variables (renaming variables source target) value
  let eliminate variables copy = VarsSet.from_list (variables copy)
  let create ~variables ~domain ~observations ~images ~prefer_true =
    if images=[] || List.exists (fun im->Array.length im<>Array.length observations) images ||
       Array.length prefer_true<>Array.length observations then invalid_arg "observations de symétrie";
    let lex_le a b =
      let less=ref f and equal=ref t in
      Array.iteri (fun i x ->
        let y=b.(i) in
        let earlier=if prefer_true.(i) then x &&& not' y else not' x &&& y in
        less := !less ||| (!equal &&& earlier);
        equal := !equal &&& equivalence x y
      ) a;
      !less ||| !equal in
    let canonical=domain &&& all (List.map (lex_le observations) images) in
    let stats={relation_seconds=0.;transition_seconds=0.;raw_transition_seconds=0.;expansion_seconds=0.} in
    let relation=lazy (
      let started=Unix.gettimeofday () in
      let raw_domain=rename variables 0 1 domain in
      let rs=List.map (fun image ->
        let image=Array.map (rename variables 0 1) image in
        raw_domain &&& domain &&& all (Array.to_list (Array.mapi (fun i x -> equivalence x image.(i)) observations))
      ) images in
      let bit_identity=raw_domain &&& domain &&& all (List.map2 equal_var (variables 0) (variables 1)) in
      if not (equals (List.hd rs) bit_identity) then
        invalid_arg "Encoding non injectif : observations incomplètes ou états incohérents";
      let remove0=eliminate variables 0 in
      List.iter (fun r ->
        if not (equals (and_exists remove0 r t) raw_domain) then
          invalid_arg "le domaine n'est pas fermé par les symétries") rs;
      let result=canonical &&& any rs in
      stats.relation_seconds <- stats.relation_seconds +. Unix.gettimeofday () -. started;
      result) in
    {variables;canonical;relation;stats;expanded=Hashtbl.create 16}
  let relation c = Lazy.force c.relation
  let is_canonical c copy = rename c.variables 0 copy c.canonical
  let canonicalize c raw = and_exists (eliminate c.variables 1) (relation c) raw
  let expand_copy1 c states = and_exists (eliminate c.variables 0) (relation c) states
  let expand c states =
    if equals states f then f else match Hashtbl.find_opt c.expanded states with
    | Some r -> r
    | None ->
      ignore(relation c);
      let started=Unix.gettimeofday () in
      let r=and_exists_flip (eliminate c.variables 0) (renaming c.variables 1 0)
        (relation c) states in
      Hashtbl.add c.expanded states r;
      c.stats.expansion_seconds <- c.stats.expansion_seconds +. Unix.gettimeofday () -. started;
      r
  type arc = { before:B.t->B.t; after:B.t->B.t }
  let arc strategy ~source ~target ~relation:raw =
    let raw=lazy (
      let started=Unix.gettimeofday () in
      let r=Lazy.force raw in
      source.stats.raw_transition_seconds <- source.stats.raw_transition_seconds +. Unix.gettimeofday () -. started;
      r) in
    let canonical_transition=lazy (
      let raw_value=Lazy.force raw in
      let c=relation target in
      let started=Unix.gettimeofday () in
      let r=and_exists (eliminate target.variables 1)
        (raw_value &&& is_canonical source 2) c in
      source.stats.transition_seconds <- source.stats.transition_seconds +. Unix.gettimeofday () -. started;
      r) in
    let project c from into vars relation states =
      if from=into then and_exists vars relation states
      else and_exists_flip vars (renaming c.variables from into) relation states in
    let finish c copy vars relation states = match strategy with
      | Project -> canonicalize c (project c copy 1 vars relation states)
      | Filter -> project c copy 0 vars relation states &&& c.canonical
      | _ -> assert false in
    let before states = match strategy with
      | Uncanonicalized -> invalid_arg "arc quotient sans canonisation"
      | Transition ->
        project source 2 0 (eliminate target.variables 0) (Lazy.force canonical_transition) states
      | Project | Filter ->
        let rb=expand_copy1 target states in
        finish source 2 (eliminate target.variables 1) (Lazy.force raw) rb in
    let after states = match strategy with
      | Uncanonicalized -> invalid_arg "arc quotient sans canonisation"
      | Transition -> and_exists (eliminate source.variables 2) (Lazy.force canonical_transition)
          (rename source.variables 0 2 states)
      | Project | Filter ->
        let rb=project source 1 2 (eliminate source.variables 0) (relation source) states in
        finish target 1 (eliminate source.variables 2) (Lazy.force raw) rb in
    {before;after}
end
