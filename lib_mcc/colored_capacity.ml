module Model = Colored_pnml.Model
open Colored_pnml.Model
module P = Colored_pnml.Parametric
module Net = Petri_reduction.Net

let totals ~check net =
  let incidence=Petri_reduction.Incidence.make net in
  if Array.length net.Net.places>384 || Array.length net.transitions>20_000 then [||] else
  (Petri_reduction.Invariants.find ~check incidence).nonnegative

let bounds ~check invariant initial limits =
  check();
  let total=Array.fold_left Z.add Z.zero (Array.mapi(fun i w->Z.mul w initial.(i))invariant) in
  Array.iteri(fun i w->
    if Z.sign w>0 then
      let upper=Z.div total w in
      limits.(i)<-Some(Option.fold ~none:upper ~some:(Z.min upper)limits.(i)))invariant

let global ~check net =
  let limits=Array.make (Array.length net.Net.places) None in
  let initial=Array.map(fun (place:Net.place)->place.initial)net.places in
  Array.iter(fun invariant->bounds ~check invariant initial limits)(totals ~check net);
  limits

let aliases model (event:Model.event) =
  let parent=Array.init (Array.length model.variables) Fun.id in
  let rec root i=if parent.(i)=i then i else root parent.(i) in
  let rec join = function
    | And terms->List.iter join terms
    | Compare(Eq,{value=Variable a;sort=sa},{value=Variable b;sort=sb}) when sa=sb ->
      let a=root a and b=root b in
      parent.(max a b)<-min a b
    | _->() in
  join event.guard;
  root

let first_sort (place:place) =
  match place.sort.domain with Product fields->fields.(0) | _->place.sort

let project ~check model events =
  let count=Array.length model.places in
  let result=Array.make count None in
  let coordinate (term:P.term) =
    match model.places.(term.place).sort.domain,term.color.value with
    | Product _,Tuple fields->Some fields.(0)
    | Product _,_->None
    | _,_->Some term.color in
  let rec key root (expression:expression) =
    match expression.value with
    | Variable v->Some(`Variable(root v))
    | Constant n->Some(`Constant n)
    | Shift (arg,d)->Option.map(fun value->`Shift(value,d))(key root arg)
    | _->None in
  let supported=Array.make count true in
  Array.iter(fun (event:P.event)->
    let root=aliases model event.original in
    List.iter(fun (term:P.term)->
      if Option.bind (coordinate term) (key root)=None then supported.(term.place)<-false)
      (event.consume@event.produce))events;
  Array.to_list model.places |> List.map first_sort |> List.sort_uniq compare
  |> List.iter(fun sort ->
    check();
    let selected=Array.make count false in
    Array.iteri(fun p place->selected.(p)<-supported.(p) && first_sort place=sort)model.places;
    let places=Array.map(fun (place:place)->Net.{id=place.id;initial=Z.zero})model.places in
    let rows=Array.to_list events |> List.concat_map(fun (event:P.event)->
      let root=aliases model event.original in
      let per_key=Hashtbl.create 8 in
      let record side (term:P.term) =
        if selected.(term.place) then begin
          let selector=Option.get (Option.bind (coordinate term) (key root)) in
          let pre,post=Option.value ~default:([],[]) (Hashtbl.find_opt per_key selector) in
          let arc=term.place,term.weight in
          Hashtbl.replace per_key selector (if side then arc::pre,post else pre,arc::post)
        end in
      List.iter (record true) event.consume;
      List.iter (record false) event.produce;
      Hashtbl.to_seq per_key |> List.of_seq |> List.sort compare |> List.map snd) in
    let rows=List.mapi(fun i (pre,post)->Net.transition (string_of_int i) pre post)rows in
    let net=Net.{places;transitions=Array.of_list rows} in
    let invariants=totals ~check net in
    let initial=Array.mapi(fun p (place:place)->
      if not selected.(p) then [||] else
      let stride=place.sort.size/sort.size in
      let bags=Array.make sort.size Z.zero in
      Int_map.iter(fun rank n->
        let slot=rank/stride in bags.(slot)<-Z.add bags.(slot)n)place.initial;
      bags)model.places in
    (* Each row is the effect for one symbolic selector. If multiple selectors
       denote the same color, the effect for that color is a sum of rows. *)
    let limits=Array.make count None in
    Array.iter(fun invariant->
      check();
      let total=ref Z.zero in
      for color=0 to sort.size-1 do
        check();
        let value=ref Z.zero in
        Array.iteri(fun p w->
          if selected.(p) && Z.sign w>0 then value:=Z.add !value (Z.mul w initial.(p).(color)))invariant;
        total:=Z.max !total !value
      done;
      Array.iteri(fun p w->
        if selected.(p) && Z.sign w>0 then
          let upper=Z.div !total w in
          limits.(p)<-Some(Option.fold ~none:upper ~some:(Z.min upper)limits.(p)))invariant)invariants;
    Array.iteri(fun p limit->if selected.(p) then result.(p)<-limit)limits);
  result
