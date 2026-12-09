open Model

type term = { place : int; weight : Z.t; color : expression }
type event = { original : Model.event; demand : term list; read : term list;
               consume : term list; produce : term list }

module Terms = Map.Make (struct
  type t = int * expression
  let compare = compare
end)

let rec expressions acc (expression : expression) =
  match expression.value with
  | Variable v -> Int_set.add v acc
  | Shift (arg, _) -> expressions acc arg
  | Tuple fields -> Array.fold_left expressions acc fields
  | Alternatives terms -> List.fold_left expressions acc terms
  | Constant _ | All | Subset _ -> acc

let rec guard_variables acc = function
  | True -> acc
  | And terms | Or terms -> List.fold_left guard_variables acc terms
  | Compare (_, a, b) -> expressions (expressions acc a) b

let term_variables acc term = expressions acc term.color

let compile (original : Model.event) =
  let exception Unsupported_arc in
  let rec add place terms = function
    | Number (weight, color) when Z.sign weight >= 0 ->
      if Z.equal weight Z.zero then terms else
      Terms.update (place, color)
        (fun old -> Some (Z.add weight (Option.value ~default:Z.zero old))) terms
    | Add members -> List.fold_left (add place) terms members
    | Number _ | Subtract _ -> raise Unsupported_arc in
  let collect = List.fold_left (fun terms (arc : arc) -> add arc.place terms arc.inscription) Terms.empty in
  let to_terms = List.map (fun ((place, color), weight) -> {place; weight; color}) in
  let subtract left right =
    Terms.filter_map (fun key value ->
      let remaining=Z.sub value (Option.value ~default:Z.zero (Terms.find_opt key right)) in
      if Z.sign remaining>0 then Some remaining else None)left in
  try
    let before=collect original.inputs and after=collect original.outputs in
    let read=Terms.merge (fun _ a b -> match a,b with
      | Some a,Some b -> Some (Z.min a b)
      | _ -> None)before after in
    Some {original; demand=to_terms(Terms.bindings before); read=to_terms(Terms.bindings read);
      consume=to_terms(Terms.bindings(subtract before read));
      produce=to_terms(Terms.bindings(subtract after read))}
  with Unsupported_arc -> None

let visit ~check env terms =
  List.fold_left (fun bags term ->
    check();
    let bag=Option.value ~default:Int_map.empty (Int_map.find_opt term.place bags) in
    let result=ref bag in
    each_value ~check env term.color (fun rank -> result:=add_token rank term.weight !result);
    Int_map.add term.place !result bags) Int_map.empty terms

type factor = { event : int; reads : (int * int) list; multiplier : Z.t }
type unfolding = { model : Model.t; original_places : int; factors : factor list }

let fixed_total place arcs =
  List.fold_left (fun acc (arc:arc) ->
    if arc.place<>place then acc else
    Option.bind acc (fun total -> Option.map (Z.add total) (fixed_count arc.inscription)))
    (Some Z.zero) arcs

let unfold ~check ~factor_reads (model:Model.t) =
  let original_places=Array.length model.places in
  if not factor_reads then {model;original_places;factors=[]} else
  let plans=Array.map compile model.events in
  let totals=Hashtbl.create 8 in
  let has_totals place =
    match Hashtbl.find_opt totals place with
    | Some value -> Option.is_some value
    | None ->
      let values=Array.map(fun (event:Model.event) ->
        check();
        Option.bind (fixed_total place event.inputs) (fun before ->
          Option.map (fun after -> before,after) (fixed_total place event.outputs))) model.events in
      let value=if Array.for_all Option.is_some values && not(constant_marking model place)
        then Some(Array.map Option.get values) else None in
      Hashtbl.add totals place value;
      Option.is_some value in
  let factors=Array.to_list(Array.mapi(fun event plan ->
    check();
    Option.bind plan (fun plan ->
      let writes=List.fold_left term_variables
        (guard_variables Int_set.empty plan.original.guard)(plan.consume@plan.produce) in
      let upper=List.map(fun term -> term.place) (plan.consume@plan.produce) in
      let reads=List.filter_map(fun term -> match term.color.value with
        | Variable variable when Z.equal term.weight Z.one
            && term.color.sort=model.places.(term.place).sort
            && model.variables.(variable).size>1
            && not(Int_set.mem variable writes) && not(List.mem term.place upper)
            && List.for_all(fun other -> other=term ||
              (other.place<>term.place &&
                not(Int_set.mem variable (term_variables Int_set.empty other))))plan.read
            && has_totals term.place -> Some(term.place,variable)
        | _ -> None)plan.read in
      if reads=[] then None else
      let multiplier=List.fold_left(fun n (_,v)->Z.mul n (Z.of_int model.variables.(v).size))Z.one reads in
      Some {event;reads;multiplier}))plans) |> List.filter_map Fun.id in
  let used=List.concat_map (fun factor -> List.map fst factor.reads) factors |> List.sort_uniq Int.compare in
  if used=[] then {model;original_places;factors=[]} else
  let auxiliary=Array.of_list used in
  let dot={name="";size=1;domain=Dot} in
  let names=Hashtbl.create original_places in
  Array.iter(fun (place:place)->Hashtbl.add names place.id ())model.places;
  let rec fresh id=if Hashtbl.mem names id then fresh (id^"_") else id in
  let aux_place place =
    let initial=Int_map.fold (fun _ amount total -> Z.add amount total) model.places.(place).initial Z.zero in
    let id=fresh ("colored_total_"^string_of_int place) in
    Hashtbl.add names id ();
    {id;sort=dot;initial=add_token 0 initial Int_map.empty} in
  let by_event=Array.make (Array.length model.events) [] in
  List.iter(fun factor->by_event.(factor.event)<-factor.reads)factors;
  let events=Array.mapi(fun index (event:Model.event) ->
    check();
    let reads=by_event.(index) in
    let keep (arc:arc)=not(List.mem_assoc arc.place reads) in
    let lift side arcs =
      Array.fold_left(fun (p,arcs) place ->
        let before,after=(Option.get (Hashtbl.find totals place)).(index) in
        let weight=side (before,after) in
        let arcs=if Z.sign weight=0 then arcs else
          {place=p;inscription=Number(weight,{sort=dot;value=Constant 0})}::arcs in
        p+1,arcs)(original_places,List.filter keep arcs)auxiliary |> snd in
    {event with inputs=lift fst event.inputs; outputs=lift snd event.outputs;
      variables=List.filter(fun v->not(List.exists(fun (_,read)->read=v)reads))event.variables}
  )model.events in
  {model={model with places=Array.append model.places (Array.map aux_place auxiliary);events};
   original_places;factors}
