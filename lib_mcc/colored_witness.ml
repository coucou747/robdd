(* A bounded best-first witness search. Only an actual successor can prove
   a goal. Neither the score nor exhaustion of this search yields a verdict. *)

type score = (Z.t * Z.t) option

let compare_score a b =
  match a,b with
  | Some(a,da),Some(b,db)->
    let order=Z.compare a b in if order<>0 then order else Z.compare da db
  | None,None->0
  | None,_->1
  | _,None-> -1

let scores ~check (plan:Colored_slots.plan) =
  let net=Colored_invariants.aggregate plan in
  let places=Colored_slots.index (Array.to_list(Array.map Colored_slots.place_id (Colored_slots.places plan))) in
  let lookup=Hashtbl.find places in
  let producers=Array.make (Array.length net.places) [] in
  Array.iter(fun (event:Petri.transition)->
      check();
      List.iter(fun (p,delta)->if Z.sign delta>0 then producers.(p)<-event::producers.(p))event.delta)
    net.transitions;
  let potential_weights place =
    (* Prefer a chain of empty, similarly typed places that supply one token
       to the next stage. Bounds use the measured maximum gain of the
       potential over ALL events, including events outside the chain. *)
    let rec upstream seen place weights =
      match producers.(place) with
      | [event] when Z.equal (Petri.delta event place) Z.one->
        (match List.filter_map(fun (p,delta)->
            if Z.equal delta Z.minus_one && Z.equal net.places.(p).initial Z.zero
               && Colored_slots.same_place_sorts plan p place && not(List.mem p seen)
            then Some p else None)event.delta with
         | [p]->upstream (p::seen) p (p::weights)
         | _->weights)
      | _->weights in
    upstream [place] place [place]
    |> List.mapi(fun i p->p,Z.of_int(i+1)) in
  let current=ref Colored_slots.initial and generation=ref 0 in
  let totals=Array.make (Array.length (Colored_slots.places plan)) Z.zero in
  let seen=Array.make (Array.length (Colored_slots.places plan)) (-1) in
  let total p =
    if seen.(p)<> !generation then begin
      seen.(p)<- !generation;
      totals.(p)<-Colored_slots.token_total plan !current p
    end;
    totals.(p) in
  let dot weights value =
    List.fold_left(fun sum (p,w)->Z.add sum (Z.mul w (value p)))Z.zero weights in
  let distance threshold weights =
    let gain=Array.fold_left(fun best event->
        check();
        Z.max best (dot weights (Petri.delta event)))Z.one net.transitions in
    fun ()->Z.cdiv (Z.max Z.zero (Z.sub threshold (dot weights total))) gain in
  let unknown=Some(Z.one,Z.one) and zero=Some(Z.zero,Z.zero) in
  let combine prefer scores identity () =
    List.fold_left(fun best score->let score=score() in
      if prefer(compare_score score best) then score else best)identity scores in
  let rec compile positive = function
    | Property.Neg formula->compile (not positive) formula
    | Property.True->(fun ()->if positive then zero else None)
    | Property.False->(fun ()->if positive then None else zero)
    | Property.And fs when positive->conjunction positive fs
    | Property.Or fs when not positive->conjunction positive fs
    | Property.And fs | Property.Or fs->disjunction positive fs
    | Property.Le(left,right)->
      (match Property.linear ~check lookup left right with
       | Some(offset,[])->(fun ()->if (Z.sign offset<=0)=positive then zero else None)
       | Some(offset,terms)->
         let threshold,weights=if positive then offset,List.map(fun (p,w)->p,Z.neg w)terms
           else Z.succ(Z.neg offset),terms in
         let direct=distance threshold weights in
         let upstream=match weights with
           | [place,w] when Z.equal w Z.one && Z.sign threshold>0->
             let weights=potential_weights place in
             distance (Z.mul threshold (Z.of_int(List.length weights))) weights
           | _->direct in
         fun ()->let deficit=direct() in Some(Z.max deficit (upstream()),deficit)
       | None->
         let eval=Property.eval_integer_with (fun ids->
             List.fold_left(fun n id->Z.add n (total(lookup id))) Z.zero ids) in
         fun ()->if Z.leq (eval left) (eval right)=positive then zero else unknown)
    | _->invalid_arg "expected a cardinality predicate"
  and conjunction positive fs =
    combine (fun order->order>0) (List.map (compile positive) fs) zero
  and disjunction positive = function
      | []->(fun ()->None)
    | first::rest->
      let first=compile positive first and rest=List.map (compile positive) rest in
      fun ()->combine (fun order->order<0) rest (first())() in
  fun formula->
    let score=compile true formula in
    fun marking->
      current:=marking;incr generation;score()

type node = { marking:Colored_slots.marking; score:score; depth:int; order:int }

module Pending = Pqueue.MakeMin(struct
  type t=node
  let compare a b =
    let score=compare_score a.score b.score in
    if score<>0 then score else
      let depth=Int.compare a.depth b.depth in
      if depth<>0 then depth else Int.compare a.order b.order
end)

let search ~check ~deadline ~memory ?symmetry ~score ~observe ~is_open plan =
  let pending=Pending.create() and visited=Colored_slots.States.create 128 in
  let exception Stop in
  let check () =
    check();
    if Unix.gettimeofday()>=deadline then raise Stop in
  let push depth marking =
    if not(Colored_slots.States.mem visited marking) then begin
      let order=Colored_slots.States.length visited in
      if order>=100_000 then raise Stop;
      if order land 1023=0 && (Gc.quick_stat()).heap_words>memory/(Sys.word_size/8)/4 then begin
        Gc.full_major();
        if (Gc.stat()).live_words>memory/(Sys.word_size/8)/4 then raise Stop
      end;
      Colored_slots.States.add visited marking ();
      observe depth marking;
      if not(is_open()) then raise Stop;
      Pending.add pending {marking;score=score marking;depth;order}
    end in
  let rec visit () =
    check();
    match Pending.pop_min pending with
    | None->()
    | Some node->
      Colored_slots.each_marking_successor ~check ?symmetry plan node.marking
        (fun _ marking->check();push (node.depth+1) marking);
      visit() in
  (try push 0 Colored_slots.initial;visit() with Stop->());
  Colored_slots.States.length visited
