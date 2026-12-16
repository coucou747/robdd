type t = {
  bounds : Z.t option array;
  sums : (int array * Z.t) list;
  paired : bool array;
}

(* Opposite incidence columns identify pairs that exchange tokens.
   After removing these pairs, join the remaining effects of each firing.
   A component with zero change on every firing has a conserved sum. *)
let analyze ~check (net:Petri.t) =
  let n=Array.length net.places in
  let columns=Array.make n [] in
  Array.iteri(fun event (tr:Petri.transition)->
    check();List.iter(fun (p,d)->columns.(p)<-(event,d)::columns.(p))tr.delta
  )net.transitions;
  let paired=Array.make n false and pairs=ref [] in
  let pending=Hashtbl.create n in
  Array.iteri(fun p effects->
    check();
    if effects<>[] then begin
      let opposite=List.map(fun (t,d)->t,Z.neg d)effects in
      match Hashtbl.find_opt pending opposite with
      | Some(q::rest)->
        Hashtbl.replace pending opposite rest;
        paired.(p)<-true;paired.(q)<-true;
        pairs:=[|q;p|]::!pairs
      | _->
        let peers=Option.value ~default:[] (Hashtbl.find_opt pending effects) in
        Hashtbl.replace pending effects (p::peers)
    end)columns;
  let parent=Array.init n Fun.id and sizes=Array.make n 1 in
  let rec root i=
    if parent.(i)=i then i else let j=root parent.(i) in parent.(i)<-j;j in
  let union p q=
    let p=root p and q=root q in
    if p<>q then begin
      let a,b=if sizes.(p)>=sizes.(q) then p,q else q,p in
      parent.(b)<-a;sizes.(a)<-sizes.(a)+sizes.(b)
    end in
  let residual (tr:Petri.transition)=List.filter(fun (p,_)->not paired.(p))tr.delta in
  Array.iter(fun tr->
    check();
    match residual tr with
    | []->()
    | (p,_)::rest->List.iter(fun (q,_)->union p q)rest
  )net.transitions;
  let invalid=Array.make n false in
  Array.iter(fun tr->
    check();
    match residual tr with
    | []->()
    | ((p,_)::_ as changes)->
      if not(Z.equal (List.fold_left(fun d (_,value)->Z.add d value)Z.zero changes)Z.zero)
      then invalid.(root p)<-true
  )net.transitions;
  let components=Array.make n [] in
  Array.iteri(fun p is_paired->
    check();
    if not is_paired then begin
      let g=root p in
      if not invalid.(g) then components.(g)<-p::components.(g)
    end)paired;
  let groups=Array.fold_left(fun groups ps->match ps with
    | []->groups | _->Array.of_list ps::groups)!pairs components in
  let bounds=Array.make n None in
  let sums=List.map(fun ps->
    check();
    let total=Array.fold_left(fun sum p->Z.add sum net.places.(p).initial)Z.zero ps in
    Array.iter(fun p->bounds.(p)<-Some total)ps;
    ps,total)groups in
  {bounds;sums;paired}

let affected_places ?(ctl=false) ~check net roots =
  let place=Property.place_lookup net and transition=Property.transition_lookup net in
  let found=Hashtbl.create 16 in
  let add p=Hashtbl.replace found p () in
  let rec visit_integer = function
    | Property.Constant _->()
    | Tokens ids->List.iter(fun id->add(place id))ids
    | Sum xs | Product xs->List.iter visit_integer xs
    | Difference(a,b)->visit_integer a;visit_integer b in
  let rec visit f=
    check();
    let open Property in
    match f with
    | Deadlock->false
    | Le(a,b)->visit_integer a;visit_integer b;true
    | Fireable ids->List.iter(fun id->List.iter(fun(p,_)->add p)(transition id).Petri.pre)ids;true
    | True | False->true
    | Neg f | AX f | AF f | AG f->visit f
    | And fs | Or fs->List.for_all visit fs
    | AU(a,b)->visit a && visit b
    | (EX f | EF f | EG f) when ctl->visit f
    | EU(a,b) when ctl->visit a && visit b
    | _->false in
  if List.for_all visit roots then Some(Hashtbl.to_seq_keys found |> List.of_seq |> List.sort Int.compare)
  else None

let simplify_atoms ~check net structure =
  let place=Property.place_lookup net in
  let upper terms =
    List.fold_left(fun total (p,w)->
      if Z.sign w<=0 then total else
      Option.bind total(fun n->Option.map(fun cap->Z.add n (Z.mul w cap))structure.bounds.(p))
    )(Some Z.zero)terms in
  function
  | Property.Le(a,b) as formula->
    (match Property.linear ~check place a b with
     | Some(offset,terms)->
       if Option.fold ~none:false ~some:(fun cap->Z.sign(Z.add offset cap)<=0)(upper terms)
       then Property.True
       else if Option.fold ~none:false ~some:(fun cap->Z.gt offset cap)
         (upper (List.map(fun (p,w)->p,Z.neg w)terms))
       then Property.False else formula
     | None->formula)
  | formula->formula
