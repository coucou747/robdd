type integer = Constant of Z.t | Tokens of string list | Sum of integer list | Product of integer list | Difference of integer * integer
type formula = True | False | Deadlock | Fireable of string list | Le of integer * integer | Neg of formula
  | And of formula list | Or of formula list | EX of formula | AX of formula | EF of formula | AF of formula
  | EG of formula | AG of formula | EU of formula * formula | AU of formula * formula
type context = { exam : string; properties : formula list }
type mapping = {
  constant_places : (string * Z.t) list;
  place_aliases : (string * string) list;
  transition_aliases : (string * string) list;
  disabled_transitions : string list;
}

let mapping net (constants : Constants.result) (duplicates : Duplicates.t) =
  let constant_places = List.map (fun (i, value) -> net.Net.places.(i).id, value) constants.Constants.values in
  let aliases classes ids = List.concat_map (fun members ->
    let representative = ids.(members.(0)) in
    Array.to_list members |> List.filter_map (fun i -> if i=members.(0) then None else Some(ids.(i), representative))
  ) classes in
  let places = Array.map (fun (p : Net.place) -> p.id) net.Net.places in
  let transitions = Array.map (fun (t : Net.transition) -> t.id) net.transitions in
  { constant_places;
    place_aliases=aliases duplicates.Duplicates.places places;
    transition_aliases=aliases duplicates.transitions transitions;
    disabled_transitions=[] }

let place_representative mapping id =
  match List.assoc_opt id mapping.place_aliases with Some representative -> representative | None -> id
let transition_representative mapping id =
  match List.assoc_opt id mapping.transition_aliases with Some representative -> representative | None -> id

let rec rewrite_integer mapping = function
  | Constant _ as value -> value
  | Tokens ids ->
    let terms = List.map (fun id -> match List.assoc_opt id mapping.constant_places with
      | Some value -> Constant value
      | None -> Tokens [place_representative mapping id]) ids in
    (match terms with [term] -> term | _ -> Sum terms)
  | Sum xs -> Sum (List.map (rewrite_integer mapping) xs)
  | Product xs -> Product (List.map (rewrite_integer mapping) xs)
  | Difference (a,b) -> Difference (rewrite_integer mapping a, rewrite_integer mapping b)

let rec rewrite_formula mapping = function
  | True -> True | False -> False | Deadlock -> Deadlock
  | Fireable ids -> Fireable (List.filter_map (fun id ->
      if List.mem id mapping.disabled_transitions then None
      else Some (transition_representative mapping id)) ids)
  | Le (a,b) -> Le (rewrite_integer mapping a, rewrite_integer mapping b)
  | Neg f -> Neg (rewrite_formula mapping f)
  | And fs -> And (List.map (rewrite_formula mapping) fs)
  | Or fs -> Or (List.map (rewrite_formula mapping) fs)
  | EX f -> EX (rewrite_formula mapping f) | AX f -> AX (rewrite_formula mapping f)
  | EF f -> EF (rewrite_formula mapping f) | AF f -> AF (rewrite_formula mapping f)
  | EG f -> EG (rewrite_formula mapping f) | AG f -> AG (rewrite_formula mapping f)
  | EU (a,b) -> EU (rewrite_formula mapping a, rewrite_formula mapping b)
  | AU (a,b) -> AU (rewrite_formula mapping a, rewrite_formula mapping b)

let rewrite_context mapping context =
  { context with properties=List.map (rewrite_formula mapping) context.properties }

let rec validate_integer place_ids = function
  | Constant _ -> ()
  | Tokens ids -> List.iter (fun id -> if not (List.mem id place_ids) then invalid_arg ("unknown property place " ^ id)) ids
  | Sum xs | Product xs -> List.iter (validate_integer place_ids) xs
  | Difference (a, b) -> validate_integer place_ids a; validate_integer place_ids b

let rec validate place_ids transition_ids = function
  | True | False | Deadlock -> ()
  | Fireable ids -> List.iter (fun id -> if not (List.mem id transition_ids) then invalid_arg ("unknown property transition " ^ id)) ids
  | Le (a, b) -> validate_integer place_ids a; validate_integer place_ids b
  | Neg f | EX f | AX f | EF f | AF f | EG f | AG f -> validate place_ids transition_ids f
  | And fs | Or fs -> List.iter (validate place_ids transition_ids) fs
  | EU (a, b) | AU (a, b) -> validate place_ids transition_ids a; validate place_ids transition_ids b

let validate_context net context =
  let place_ids = Array.to_list (Array.map (fun (p : Net.place) -> p.id) net.Net.places) in
  let transition_ids = Array.to_list (Array.map (fun (t : Net.transition) -> t.id) net.transitions) in
  List.iter (validate place_ids transition_ids) context.properties

let exam_requires_formula = function
  | "UpperBounds" | "ReachabilityCardinality" | "ReachabilityFireability"
  | "CTLCardinality" | "CTLFireability" | "LTLCardinality" | "LTLFireability" -> true
  | _ -> false
