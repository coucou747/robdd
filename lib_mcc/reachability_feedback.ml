open Property

type t = {
  net : Petri.t;
  place : string -> int;
  lower : Z.t array;
  upper : Z.t option array;
  dead : (string, unit) Hashtbl.t;
  mutable total : Z.t option;
}

let create net =
  let count=Array.length net.Petri.places in
  {net;place=Property.place_lookup net;lower=Array.make count Z.zero;
   upper=Array.make count None;dead=Hashtbl.create 16;total=None}

let require_bound lower upper =
  if Z.gt lower upper then
    Status.fail Internal_error "reachability certificate contradicts the initial marking"

let cap_total facts cap =
  let initial=Array.fold_left(fun n (p:Petri.place)->Z.add n p.initial)Z.zero facts.net.places in
  require_bound initial cap;
  facts.total<-Some(Option.fold ~none:cap ~some:(Z.min cap)facts.total)

let total_bound facts = facts.total

let sum_bounds facts =
  match facts.total with
  | None->[]
  | Some total->[Array.init (Array.length facts.upper) Fun.id,total]

(* A refuted reachability target is absent from every reachable marking. *)
let forbid facts target =
  let upper id n =
    let p=facts.place id in
    require_bound facts.net.places.(p).initial n;
    facts.upper.(p)<-Some(Option.fold ~none:n ~some:(Z.min n)facts.upper.(p)) in
  let lower id n =
    let p=facts.place id in
    require_bound n facts.net.places.(p).initial;
    facts.lower.(p)<-Z.max n facts.lower.(p) in
  let rec learn = function
    | Or formulas->List.iter learn formulas
    | Neg(And formulas)->List.iter(fun formula->learn(Neg formula))formulas
    | Neg(Neg formula)->learn formula
    | Le(Constant n,Tokens [id])->upper id (Z.pred n)
    | Le(Constant n,Tokens ids)
      when List.length ids=Array.length facts.upper
        && List.length (List.sort_uniq String.compare ids)=List.length ids->
      cap_total facts (Z.pred n)
    | Neg(Le(Tokens [id],Constant n))->upper id n
    | Le(Tokens [id],Constant n)->lower id (Z.succ n)
    | Neg(Le(Constant n,Tokens [id]))->lower id n
    | Fireable ids->List.iter(fun id->Hashtbl.replace facts.dead id ())ids
    | _->() in
  learn target

(* These targets are upward closed, so a completed backward coverability
   search can prove that they are unreachable even on an unbounded net. *)
let demands ~check ~transition facts target =
  let exception Too_many_demands in
  let limit=128 in
  let bounded goals =
    let goals=List.sort_uniq compare goals in
    if List.length goals>limit then raise Too_many_demands;
    goals in
  let rec combine a b=match a,b with
    | [],rest | rest,[]->rest
    | (p,n)::ps,(q,m)::qs when p=q->(p,Z.max n m)::combine ps qs
    | (p,n)::ps,(q,_)::_ when p<q->(p,n)::combine ps b
    | _,(q,m)::qs->(q,m)::combine a qs in
  let rec collect formula =
    check();
    match formula with
    | True->Some [[]]
    | False->Some []
    | Neg(Neg formula)->collect formula
    | Le(Constant n,Tokens [id]) when Z.sign n>0->Some [[facts.place id,n]]
    | Neg(Le(Tokens [id],Constant n)) when Z.sign n>=0->Some [[facts.place id,Z.succ n]]
    | Fireable ids->Some(bounded(List.map(fun id->check();(transition id).Petri.pre)ids))
    | Or formulas->List.fold_left(fun previous formula->
        Option.bind previous(fun goals->Option.map(fun rest->bounded(goals@rest))(collect formula))
      )(Some [])formulas
    | And formulas->List.fold_left(fun previous formula->
        Option.bind previous(fun goals->Option.map(fun rest->
          if List.length goals*List.length rest>limit then raise Too_many_demands;
          bounded(List.concat_map(fun a->List.map(combine a)rest)goals)
        )(collect formula))
      )(Some [[]])formulas
    | _->None in
  try collect target with Too_many_demands->None

let certified_bounds facts =
  Array.to_list(Array.mapi(fun p (place:Petri.place)->
    let upper=match facts.upper.(p),facts.total with
      | Some local,Some total->Some(Z.min local total)
      | Some cap,None | None,Some cap->Some cap
      | None,None->None in
    Option.map(fun cap->place.id,cap)upper)facts.net.places)
  |> List.filter_map Fun.id

let reduce ~check facts =
  if Hashtbl.length facts.dead=0 && not(Array.exists Option.is_some facts.upper) then None else
  let net=facts.net in
  let renumber=Array.make (Array.length net.places) (-1) in
  let constants=Hashtbl.create 16 and kept=ref 0 in
  let places=Array.to_list(Array.mapi(fun p (place:Petri.place)->
    check();
    if facts.upper.(p)=Some facts.lower.(p) then begin
      Hashtbl.add constants place.id facts.lower.(p);
      None
    end else begin
      renumber.(p)<- !kept;
      incr kept;
      Some place
    end)net.places) |> List.filter_map Fun.id |> Array.of_list in
  let arcs terms=List.filter_map(fun (p,n)->
    if renumber.(p)<0 then None else Some(renumber.(p),n))terms in
  let removed=ref 0 in
  let transitions=Array.to_list net.transitions |> List.filter_map(fun (tr:Petri.transition)->
    check();
    if Hashtbl.mem facts.dead tr.id ||
       List.exists(fun (p,n)->Option.fold ~none:false ~some:(fun cap->Z.gt n cap)facts.upper.(p))tr.pre ||
       List.exists(fun (p,_)->renumber.(p)<0)tr.delta
    then begin
      Hashtbl.replace facts.dead tr.id ();
      incr removed;
      None
    end else if Hashtbl.length constants=0 then Some tr
    else Some(Petri.Arcs.transition tr.id (arcs tr.pre) (arcs tr.post))) |> Array.of_list in
  if !removed=0 && Hashtbl.length constants=0 then None else
  let rec integer = function
    | Tokens ids->
      let total,places=List.fold_right(fun id (total,places)->
        match Hashtbl.find_opt constants id with
        | Some n->Z.add total n,places
        | None->total,id::places)ids (Z.zero,[]) in
      (match places with []->Constant total | _ when Z.equal total Z.zero->Tokens places
        | _->Sum[Constant total;Tokens places])
    | Constant _ as value->value
    | Sum terms->Sum(List.map integer terms)
    | Product terms->Product(List.map integer terms)
    | Difference(a,b)->Difference(integer a,integer b) in
  let rec rewrite = function
    | Fireable ids->
      (match List.filter(fun id->not(Hashtbl.mem facts.dead id))ids with
       | []->False | ids->Fireable ids)
    | Le(a,b)->Le(integer a,integer b)
    | Neg formula->Neg(rewrite formula)
    | And formulas->And(List.map rewrite formulas)
    | Or formulas->Or(List.map rewrite formulas)
    | EX x->EX(rewrite x) | AX x->AX(rewrite x)
    | EF x->EF(rewrite x) | AF x->AF(rewrite x)
    | EG x->EG(rewrite x) | AG x->AG(rewrite x)
    | EU(a,b)->EU(rewrite a,rewrite b) | AU(a,b)->AU(rewrite a,rewrite b)
    | (True|False|Deadlock) as atom->atom in
  Some(Petri.{places;transitions;metadata=[]},rewrite,
    ["constant_places",`Int(Hashtbl.length constants);"dead_transitions",`Int !removed])
