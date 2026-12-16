type sum = { terms : (int * Z.t) list; limit : Z.t; exact : bool }

(* Close a unit sum by adding places that pay for an increase. The answer is
   certified only after the sum has nonpositive change on every transition. *)
let nonincreasing_unit_sum ~check (net:Petri.t) seed =
  let members=Hashtbl.create 16 in
  Hashtbl.add members seed ();
  let increases (tr:Petri.transition) =
    check();
    Z.sign(List.fold_left(fun n (p,delta)->
      if Hashtbl.mem members p then Z.add n delta else n)Z.zero tr.delta)>0 in
  let rec close remaining =
    match Array.find_opt increases net.transitions with
    | None->
      let terms=Hashtbl.to_seq_keys members |>List.of_seq |>List.sort Int.compare
        |>List.map(fun p->p,Z.one) in
      Some {terms;limit=List.fold_left(fun n (p,_)->Z.add n net.places.(p).initial)Z.zero terms;
            exact=false}
    | Some tr when remaining>0->
      let source=List.fold_left(fun best ((p,delta) as source)->
        if Z.sign delta>=0 || Hashtbl.mem members p then best else
        match best with
        | Some(q,weight) when
          let by_initial=Z.compare net.places.(p).initial net.places.(q).initial in
          by_initial>0 || (by_initial=0 && Z.geq delta weight)->best
        | _->Some source)None tr.delta in
      Option.bind source(fun (p,_)->Hashtbl.add members p ();close(remaining-1))
    | _->None in
  close 63

let sums ~check ~initial ~vectors unit_sums =
  let seen=Hashtbl.create 32 in
  let add sums sum =
    let key=sum.terms,sum.limit in
    if Hashtbl.mem seen key then sums
    else (Hashtbl.add seen key ();sum::sums) in
  let exact=Array.fold_left(fun sums vector->
    check();
    let terms=Petri.Arcs.dense_arcs vector in
    let terms=match terms with
      | (_,w)::_ when Z.sign w<0->List.map(fun (p,w)->p,Z.neg w)terms
      | _->terms in
    if terms=[] || List.exists(fun (_,w)->Z.sign w<0)terms then sums
    else
      let limit=List.fold_left(fun n (p,w)->Z.add n (Z.mul initial.(p) w))Z.zero terms in
      add sums {terms;limit;exact=true})[] vectors in
  List.fold_left(fun sums (places,limit)->
    let terms=Array.to_list places |>List.map(fun p->p,Z.one) in
    add sums {terms;limit;exact=false})exact unit_sums

(* Index positive sums by the places mentioned in a guard. A lower bound
   outside a sum cannot contribute to its infeasibility. *)
let guard_checker ~check ~limits sums =
  let by_place=Array.make (Array.length limits) [] in
  List.iteri(fun i sum->
    check();
    List.iter(fun (p,w)->by_place.(p)<-(i,w,sum.limit)::by_place.(p))sum.terms)sums;
  let loads=Array.make (List.length sums) Z.zero in
  fun guard->
    let touched=ref [] in
    let exception Impossible in
    Fun.protect ~finally:(fun()->List.iter(fun i->loads.(i)<-Z.zero)!touched) (fun()->
      try
        List.iter(fun (p,need)->
          check();
          if Option.fold ~none:false ~some:(fun cap->Z.gt need cap)limits.(p) then raise Impossible;
          List.iter(fun (i,w,limit)->
            if Z.equal loads.(i) Z.zero then touched:=i::!touched;
            let load=Z.add loads.(i) (Z.mul need w) in
            if Z.gt load limit then raise Impossible;
            loads.(i)<-load)by_place.(p))guard;
        false
      with Impossible->true)

let merge_guards a b =
  let rec merge a b=match a,b with
    | [],rest | rest,[]->rest
    | (p,x)::left,(q,y)::right when p=q->(p,Z.max x y)::merge left right
    | ((p,_) as head)::left,(q,_)::_ when p<q->head::merge left b
    | _,head::right->head::merge a right in
  merge a b

let rewrite_linear ~bounds sums (offset,terms) =
  if sums=[] || terms=[] then offset,terms else
  let cost terms =
    List.fold_left(fun n (p,w)->n+Z.numbits(Z.mul (Z.abs w) bounds.(p)))0 terms in
  let rec improve fuel (offset,terms as original) =
    if fuel=0 then original else
    let weights=Hashtbl.create (List.length terms) in
    List.iter(fun (p,w)->Hashtbl.add weights p w)terms;
    let best=ref (cost terms,original) and remaining=ref 32 in
    List.iter(fun sum->
      if sum.exact && !remaining>0 then
        let factors=List.filter_map(fun (p,w)->
          match Hashtbl.find_opt weights p with
          | Some coefficient when Z.divisible coefficient w->Some(Z.div coefficient w)
          | _->None)sum.terms |> List.sort_uniq Z.compare in
        List.iter(fun factor->
          if !remaining>0 then begin
            decr remaining;
            let changes=List.map(fun (p,w)->p,Z.neg(Z.mul factor w))sum.terms in
            let terms=Petri.Arcs.normalize (List.rev_append terms changes) in
            let size=cost terms in
            if size<fst !best then
              best:=size,(Z.add offset (Z.mul factor sum.limit),terms)
          end)factors)sums;
    let chosen=snd !best in
    if chosen==original then original else improve (fuel-1) chosen in
  improve 2 (offset,terms)
