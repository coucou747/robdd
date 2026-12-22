type t = { auto_strat:bool; colored_engine:string; multispace:string; requests_ast:bool; seed_repeated_bounds:bool option; effect_fusion:bool; representation:string; temporaries:string; event_order:string; event_groups:string; fixed_event_groups:bool; batch_limit:int; diagnostics:bool; profile_robdd_ops:bool; bounds:string; reduction:string; exam:string; strategy:string; relation:string; relation_group_divisor:int; encoding:string; order:string; comparison_order:string; focus_property:string option; group:int; bound:Z.t; workers:int; timeout:float; memory:string }
let defaults={auto_strat=false;colored_engine="auto";multispace="auto";requests_ast=true;seed_repeated_bounds=None;effect_fusion=true;representation="auto";temporaries="auto";event_order="pnml";event_groups="size";fixed_event_groups=false;batch_limit=64;diagnostics=false;profile_robdd_ops=false;bounds="certified";reduction="structural";exam="StateSpace";strategy="bfs-frontier";relation="local";relation_group_divisor=2;encoding="binary";order="transition-interleaved";comparison_order="auto";focus_property=None;group=8;bound=Z.one;workers=4;timeout=30.;memory="16GiB"}
type backend = C68mt | Table
let backend_name = function C68mt->"c68mt" | Table->"table"
let variable_capacity = function C68mt->65_536 | Table->Sys.max_array_length
let fits backend variables=Z.leq variables (Z.of_int(variable_capacity backend))
let backend variables =
  if fits C68mt variables then C68mt
  else if fits Table variables then Table
  else Status.fail Unsupported (Printf.sprintf "requires %s variables, Table maximum is %d"
    (Z.to_string variables) (variable_capacity Table))
let symbolic_variable_limit=Z.of_int 10_000
let check_symbolic_variables variables =
  if Z.gt variables symbolic_variable_limit then
    Status.fail Variable_limit (Printf.sprintf "symbolic layout requires %s variables (limit %s)"
      (Z.to_string variables) (Z.to_string symbolic_variable_limit))
let greedy_groups c=List.mem c.relation ["groups";"groups-fixed-mask"]
let groups_relation c=c.relation="groups-same-write" || greedy_groups c
let compact_same_write c=c.relation="groups-same-write" && c.encoding="binary"
let local_relation c=c.relation="local" || compact_same_write c
let apply c k v =
  try match k with
  | "auto-strat"->{c with auto_strat=bool_of_string v}
  | "colored-engine"->{c with colored_engine=v}
  | "multispace"->{c with multispace=v}
  | "requests-ast"->{c with requests_ast=bool_of_string v}
  | "seed-repeated-bounds"->{c with seed_repeated_bounds=Some(bool_of_string v)}
  | "effect-fusion"->{c with effect_fusion=bool_of_string v}
  | "transition-repr"->{c with representation=v}
  | "temporaries"->{c with temporaries=v}
  | "event-order"->{c with event_order=v}
  | "event-groups"->{c with event_groups=v}
  | "event-groups-fixed"->{c with fixed_event_groups=bool_of_string v}
  | "batch-limit"->{c with batch_limit=int_of_string v}
  | "diagnostics"->{c with diagnostics=bool_of_string v}
  | "profile-robdd-ops"->{c with profile_robdd_ops=bool_of_string v}
  | "reduction"->{c with reduction=v}
  | "relation"->{c with relation=v}
  | "relation-group-divisor"->{c with relation_group_divisor=int_of_string v}
  | "exam"->{c with exam=v} | "strategy"->{c with strategy=v} | "encoding"->{c with encoding=v}
  | "comparison-order"->{c with comparison_order=v}
  | "focus-property"->{c with focus_property=Some v}
  | "order"->{c with order=v} | "group"->{c with group=int_of_string v} | "bound"->if v="auto" then {c with bounds="certified";bound=Z.one} else {c with bounds="uniform";bound=Z.of_string v}
  | "workers"->{c with workers=int_of_string v} | "timeout"->{c with timeout=float_of_string v}
  | "memory"->{c with memory=v} | _->Status.fail Invalid_input ("unknown option "^k)
  with Invalid_argument _ | Failure _ ->Status.fail Invalid_input ("invalid option "^k)
let scalar = function `String s->s | `Bool b->string_of_bool b | `Float f->if abs_float f>9007199254740992. then Status.fail Invalid_input "quote large exact YAML integers" else Printf.sprintf "%.17g" f | _->Status.fail Invalid_input "configuration scalar required"
let load ?model ?properties path exam c =
  let ch=open_in_bin path in
  let text=Fun.protect ~finally:(fun()->close_in ch) (fun()->really_input_string ch (in_channel_length ch)) in
  let yaml=match Yaml.of_string text with Ok v->v | Error (`Msg m)->Status.fail Invalid_input m in
  let assoc = function `O a->a | _->Status.fail Invalid_input "expected YAML mapping" in
  let fields=assoc yaml in
  let fields=match List.assoc_opt "exams" fields with
    | None->fields
    | Some es->(match List.assoc_opt exam (assoc es) with
      | None->Status.fail Invalid_input ("missing configuration exam "^exam)
      | Some section->
        let section=assoc section in
        let verify key file = match List.assoc_opt key section,file with
          | Some (`String digest),Some path when digest<>Hash.sha path->Status.fail Invalid_input ("configuration digest mismatch: "^key)
          | Some (`String _),None->Status.fail Invalid_input ("configuration requires "^key)
          | _->() in
        verify "model_sha256" model; verify "properties_sha256" properties;
        match List.assoc_opt "options" section with
        | Some (`O a)->a | _->Status.fail Invalid_input "exam has no measured options") in
  (* Older strategy files can include the backend used by their benchmark. *)
  let fields=List.remove_assoc "implementation" fields in
  List.fold_left (fun c (k,v)->apply c k (scalar v)) c fields
let memory_bytes text =
  let suffixes=["GiB",Z.shift_left Z.one 30;"MiB",Z.shift_left Z.one 20;"KiB",Z.shift_left Z.one 10] in
  let value=try
    match List.find_opt(fun (suffix,_)->String.ends_with ~suffix text) suffixes with
    | None->Z.of_string text
    | Some(suffix,mult)->Z.mul (Z.of_string(String.sub text 0 (String.length text-String.length suffix))) mult
    with _->Status.fail Invalid_input "invalid memory size" in
  if Z.sign value<=0 || not(Z.fits_int value) then Status.fail Invalid_input "memory size out of range";
  Z.to_int value
let validate c =
  ignore(memory_bytes c.memory);
  if not(List.mem c.colored_engine ["auto";"unfold";"factored-unfold";"parametric"]) then
    Status.fail Invalid_input "unknown colored engine";
  if c.colored_engine<>"auto" && c.exam<>"UpperBounds" then
    Status.fail Unsupported "colored-engine is available for UpperBounds";
  if c.bounds<>"certified" && List.mem c.colored_engine ["parametric";"factored-unfold"] then
    Status.fail Unsupported "optimized colored engines require automatic bounds";
  if not(List.mem c.multispace ["off";"auto";"force"]) then Status.fail Invalid_input "unknown multispace mode";
  if not(List.mem c.representation ["auto";"relation"]) || not(List.mem c.event_order ["pnml";"reverse";"top";"support"]) || not(List.mem c.event_groups ["size";"support";"component";"nupn";"overlap"]) || c.batch_limit<1 then Status.fail Invalid_input "invalid event options";
  if c.strategy="saturation" then Status.fail Unsupported "saturation was a hierarchical root closure; use --strategy hierarchical-closure";
  if not(List.mem c.reduction ["none";"structural"]) then Status.fail Invalid_input "unknown reduction";
  if c.workers<1 || c.workers>256 || c.group<1 || c.timeout<=0. || not(Float.is_finite c.timeout) || Z.sign c.bound<0 then Status.fail Invalid_input "invalid solver limits";
  if c.relation_group_divisor<1 then Status.fail Invalid_input "relation-group-divisor must be positive";
  if not(List.mem c.relation ["local";"partitioned";"global"] || groups_relation c) || c.relation="global" && not(List.mem c.strategy ["bfs-frontier";"bfs-reached";"explicit"]) then Status.fail Unsupported "incompatible relation strategy";
  if compact_same_write c &&
     (c.exam<>"StateSpace" || c.reduction<>"structural" || c.representation<>"auto" || c.strategy="explicit") then
    Status.fail Unsupported "compact same-write relations require a structurally reduced symbolic StateSpace examination";
  if groups_relation c && not(compact_same_write c) &&
     (c.encoding<>"nupn" || not(List.mem c.strategy ["bfs-frontier";"bfs-reached"])) then
    Status.fail Unsupported "grouped transition relations require NUPN encoding and BFS";
  if not(List.mem c.strategy ["explicit";"bfs-reached";"bfs-frontier";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"]) then Status.fail Unsupported ("strategy "^c.strategy);
  if not(List.mem c.encoding ["binary";"one-hot";"nupn"]) then Status.fail Unsupported ("encoding "^c.encoding);
  if not(List.mem c.temporaries ["auto";"shared"]) then Status.fail Invalid_input "unknown temporary variable mode";
  if c.temporaries="shared" &&
     (not(local_relation c) || c.representation<>"auto" || c.reduction<>"structural" ||
      c.encoding="nupn" || c.strategy="explicit") then
    Status.fail Unsupported "shared temporaries require a structurally reduced local symbolic layout with transition-repr auto";
  if not(List.mem c.order ["transition-interleaved";"transition-contiguous";"interaction";"nupn";"leaf-6";"hybrid";"force";"bit-interleaved"]) then Status.fail Unsupported ("order "^c.order);
  if not(List.mem c.comparison_order ["auto";"baseline";"candidate"]) then Status.fail Invalid_input "invalid comparison order";
  if Option.is_some c.focus_property && not(List.mem c.exam ["LTLCardinality";"LTLFireability"]) then
    Status.fail Invalid_input "focus-property requires an LTL examination";
  if c.order="bit-interleaved" && (c.encoding<>"binary" || c.reduction<>"structural" || c.strategy="explicit") then
    Status.fail Unsupported "bit-interleaved order requires structurally reduced binary symbolic encoding";
  if c.order="force" && c.encoding<>"nupn" then Status.fail Unsupported "FORCE order requires NUPN encoding"
let to_json c =
  let fields=["transition-repr",`String c.representation;"event-order",`String c.event_order;"event-groups",`String c.event_groups;"event-groups-fixed",`Bool c.fixed_event_groups;"batch-limit",`Int c.batch_limit;"diagnostics",`String(string_of_bool c.diagnostics);"profile-robdd-ops",`String(string_of_bool c.profile_robdd_ops);"requests-ast",`Bool c.requests_ast;"reduction",`String c.reduction;"effect-fusion",`Bool c.effect_fusion;"exam",`String c.exam;"strategy",`String c.strategy;"relation",`String c.relation;"encoding",`String c.encoding;"order",`String c.order;"group",`Int c.group;"bound",`String(if c.bounds="certified" then "auto" else Z.to_string c.bound);"workers",`Int c.workers;"timeout",`Float c.timeout;"memory",`String c.memory] in
  let fields=if c.auto_strat then ("auto-strat",`String "true")::fields else fields in
  let fields=if c.comparison_order="auto" then fields else ("comparison-order",`String c.comparison_order)::fields in
  let fields=match c.focus_property with None->fields | Some id->("focus-property",`String id)::fields in
  let fields=("multispace",`String c.multispace)::fields in
  let fields=if c.colored_engine="auto" then fields else ("colored-engine",`String c.colored_engine)::fields in
  let fields=match c.seed_repeated_bounds with
    | None->fields
    | Some enabled->("seed-repeated-bounds",`String(string_of_bool enabled))::fields in
  let fields=if greedy_groups c then ("relation-group-divisor",`Int c.relation_group_divisor)::fields else fields in
  `Assoc(if c.temporaries="auto" then fields else ("temporaries",`String c.temporaries)::fields)

let yaml_json path =
 let ch=open_in_bin path in
 let text=Fun.protect ~finally:(fun()->close_in ch) (fun()->really_input_string ch (in_channel_length ch)) in
 let rec convert = function
 | `Null->`Null | `Bool b->`Bool b | `Float f->`Float f | `String s->`String s
 | `A xs->`List(List.map convert xs) | `O xs->`Assoc(List.map(fun (k,v)->k,convert v)xs) in
 match Yaml.of_string text with Ok value->convert value | Error (`Msg m)->Status.fail Invalid_input m
