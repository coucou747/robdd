type sum = { terms : (int * Z.t) list; limit : Z.t; exact : bool }

(* Close a unit sum by adding places that pay for an increase. The answer is
   certified only after the sum has nonpositive change on every transition. *)
let nonincreasing_unit_sum ~check ?(tie_break=fun _->0) (net:Petri.t) seed =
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
          by_initial>0 || (by_initial=0 &&
            (Z.gt delta weight || (Z.equal delta weight && tie_break p>=tie_break q)))->best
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

(* Complete a signed conservation law by adding exact, positive laws
   that pay for its negative coefficients. Unlike pairwise combinations,
   this can combine any number of disjoint local conservation laws with a
   global balance. All resulting coefficients and the incidence identity
   are checked on the original net before the result is used. *)
let complete_positive ?limits ~check (net:Petri.t) ~initial ~basis ~positive
    ~unit_sums ~uncovered =
  let n=Array.length initial in
  let uncovered=Array.copy uncovered in
  (* Numerical limits and structural coverage are independent. In
     particular, an inherited coarse bound is no substitute for a law. *)
  let limits=Option.map Array.copy limits in
  let improves p cap=Option.fold ~none:false ~some:(fun limits->
    Option.fold ~none:true ~some:(fun old->Z.lt cap old)limits.(p))limits in
  let remember_bound p cap=Option.iter(fun limits->
    limits.(p)<-Some(Option.fold ~none:cap ~some:(Z.min cap)limits.(p)))limits in
  let may_improve p=Option.fold ~none:false ~some:(fun limits->
    Option.fold ~none:true ~some:(fun cap->Z.gt cap initial.(p))limits.(p))limits in
  let by_place=Array.make n [] and next_id=ref 0 in
  let total terms=List.fold_left(fun n (p,w)->Z.add n (Z.mul initial.(p) w))Z.zero terms in
  let register terms =
    let law={terms;limit=total terms;exact=true} in
    List.iter(fun (p,w)->remember_bound p (Z.div law.limit w))terms;
    incr next_id;
    List.iter(fun (p,w)->by_place.(p)<-(!next_id,law,w)::by_place.(p))terms in
  Array.iter(fun vector->
    check();
    let terms=Petri.Arcs.dense_arcs vector in
    if terms<>[] && List.for_all(fun (_,w)->Z.sign w>0)terms then register terms)positive;
  List.iter(fun places->
    check();register(Array.to_list places |>List.map(fun p->p,Z.one)))unit_sums;
  let completed=ref [] in
  let verified vector =
    Array.for_all(fun (tr:Petri.transition)->
      check();
      Z.equal Z.zero (List.fold_left(fun sum (p,d)->Z.add sum (Z.mul vector.(p) d))
        Z.zero tr.delta))net.transitions in
  let attempt sign source =
    check();
    let useful=ref false in
    let negative=ref false in
    Array.iteri(fun p w->
      let direction=sign*Z.sign w in
      if direction<0 then negative:=true;
      if direction>0 && (uncovered.(p) || may_improve p) then useful:=true)source;
    if !useful && !negative then begin
      let vector=Array.map(fun w->if sign=1 then w else Z.neg w)source in
      let deficits=Array.to_list(Array.mapi(fun p w->if Z.sign w<0 then Some p else None)vector)
        |>List.filter_map Fun.id in
      let rec close deficits =
        match List.filter(fun p->Z.sign vector.(p)<0)deficits with
        | []->true
        | missing when List.exists(fun p->by_place.(p)=[])missing->false
        | missing->
          (* Prefer a law that covers several deficits together. Selecting
             each cheapest local law separately can otherwise duplicate a
             global law that is indispensable for the final coordinate. *)
          let evaluated=Hashtbl.create 32 and best=ref None in
          List.iter(fun p->List.iter(fun (id,law,w)->
            check();
            let factor=Z.cdiv (Z.neg vector.(p)) w in
            if not(Hashtbl.mem evaluated (id,factor)) then begin
              Hashtbl.add evaluated (id,factor) ();
              let cost=Z.mul factor law.limit in
              let covered=List.fold_left(fun n (q,w)->
                if Z.sign vector.(q)<0 then Z.add n (Z.min (Z.neg vector.(q)) (Z.mul factor w))
                else n)Z.zero law.terms in
              let better=match !best with
                | None->true
                | Some(_,_,old_cost,old_covered)->
                  let cmp=Z.compare (Z.mul cost old_covered) (Z.mul old_cost covered) in
                  cmp<0 || (cmp=0 && Z.gt covered old_covered) in
              if better then best:=Some(law,factor,cost,covered)
            end)by_place.(p))missing;
          match !best with
          | None->false
          | Some(law,factor,_,_)->
            List.iter(fun (q,w)->vector.(q)<-Z.add vector.(q) (Z.mul factor w))law.terms;
            close missing in
      if close deficits && Array.for_all(fun w->Z.sign w>=0)vector then begin
        let divisor=Array.fold_left Z.gcd Z.zero vector in
        let vector=if Z.gt divisor Z.one then Array.map(fun w->Z.divexact w divisor)vector else vector in
        let terms=Petri.Arcs.dense_arcs vector in
        let cap=total terms in
        let useful=List.exists(fun(p,w)->uncovered.(p) || improves p (Z.div cap w))terms in
        if useful && verified vector then begin
          List.iter(fun(p,_)->uncovered.(p)<-false)terms;
          register terms;
          completed:=vector::!completed
        end
      end
    end in
  (* Repeat when newly covered places can enable a previously blocked
     completion. Bounds may also be tightened during each pass. *)
  let rec pass ()=
    let before=Array.fold_left(fun n missing->n+Bool.to_int missing)0 uncovered in
    Array.iter(fun v->attempt 1 v;attempt (-1) v)basis;
    let after=Array.fold_left(fun n missing->n+Bool.to_int missing)0 uncovered in
    if after>0 && after<before then pass () in
  pass();
  Array.of_list(List.rev !completed)

(* Bound a sum of all places by a cover of certified positive marking
   sums. Overlap is allowed because tokens and all coefficients are
   nonnegative. Replace individual bounds only when the cover improves them
   or supplies a bound for a previously uncovered place. *)
let total_upper ~check ~bounds sums =
  let remaining=Array.map(function Some b when Z.equal b Z.zero->false|_->true)bounds in
  let rec cover accumulated =
    let best=ref None in
    List.iter(fun law->
      check();
      let places=List.filter(fun(p,_)->remaining.(p))law.terms in
      match places with
      | []|[_]->()
      | _->
        let count=List.length places in
        let min_weight=List.fold_left(fun w (_,v)->Z.min w v)(snd(List.hd places))places in
        let cap=Z.div law.limit min_weight in
        let individual=List.fold_left(fun total (p,_)->
          match total,bounds.(p) with Some a,Some b->Some(Z.add a b)|_->None)(Some Z.zero)places in
        if Option.fold ~none:true ~some:(fun bound->Z.lt cap bound)individual then begin
          let choose=match !best with
            | None->true
            | Some(_,old_cap,old_count)->
              let cmp=Z.compare (Z.mul cap (Z.of_int old_count)) (Z.mul old_cap (Z.of_int count)) in
              cmp<0 || (cmp=0 && count>old_count) in
          if choose then best:=Some(places,cap,count)
        end)sums;
    match !best with
    | Some(places,cap,_)->
      List.iter(fun(p,_)->remaining.(p)<-false)places;
      cover (Z.add accumulated cap)
    | None->
      let answer=ref(Some accumulated) in
      Array.iteri(fun p needed->
        if needed then answer:=match !answer,bounds.(p) with
          | Some a,Some b->Some(Z.add a b) | _->None)remaining;
      !answer in
  cover Z.zero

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
