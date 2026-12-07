(* A symbolic backend for a certified functional colored place.  The first
   prototype accepts the structurally detected cyclic predecessor/copy ring:
   one product place, a key coordinate and one cyclic payload coordinate. *)
open Colored_pnml.Model
module Color = Colored_pnml.Model

module B = Robdds.Table.Make(Symbolic.V)
open B

type layout = {
  places:int;
  width:int;
  current:int array array;
  next:int array array;
  state_vars:int list;
}

type pattern = Copy_ring | Increment_gate

let vars width slots next =
  Array.init slots (fun slot->Array.init width(fun bit->
    let position=slot*width+bit in
    if next then 2*position+1 else 2*position))

let is_var index (e:expression) = match e.value with Variable v->v=index | _->false
let is_shift_var index delta (e:expression) = match e.value with
  | Shift({value=Variable v;_},d)->v=index && d=delta
  | _->false
let is_const value (e:expression) = match e.value with Constant n->n=value | _->false
let tuple2 a b (e:expression) = match e.value with
  | Tuple [|x;y|]->a x && b y
  | _->false
let rec singleton_terms = function
  | Number(weight,value) when Z.equal weight Z.one->[value]
  | Add terms->List.concat_map singleton_terms terms
  | _->[]

let guard_copy key x y = function
  | And terms ->
    List.exists(function Compare(Ne,a,b)->is_var key a && is_const 0 b || is_const 0 a && is_var key b | _->false)terms
    && List.exists(function Compare(Ne,a,b)->is_var x a && is_var y b || is_var y a && is_var x b | _->false)terms
  | _->false

let classify (model:Color.t) coordinates =
  if Array.length model.places<>1 || coordinates<>[0,0] || Array.length model.events<>2 then None else
  let place=model.places.(0) in
  match place.sort.domain with
  | Product dimensions when Array.length dimensions=2 && dimensions.(0).domain=Enumeration true
                            && dimensions.(1).domain=Enumeration true
                            && dimensions.(0).size=dimensions.(1).size && dimensions.(0).size>=2 ->
    let n=dimensions.(0).size in
    let variable_pair_at key payload shift_delta (e:expression) =
      match e.value with
      | Tuple [|key_expr;payload_expr|] ->
        (match key_expr.value,payload_expr.value with
         | Variable k,Variable p when k=key && p=payload->true
         | Shift({value=Variable k;_},delta),Variable p
           when k=key && delta=shift_delta && p=payload->true
         | _->false)
      | _->false in
    let copy_patterns (event:event) =
      match List.concat_map(fun arc->singleton_terms arc.inscription)event.inputs,
            List.concat_map(fun arc->singleton_terms arc.inscription)event.outputs with
      | [first;second],[out_first;out_second]->
        (match first.value,second.value with
         | Tuple [|{value=Variable key;_};{value=Variable x;_}|],
           Tuple [|{value=Shift({value=Variable key2;_},-1);_};{value=Variable y;_}|]
           when key=key2 && variable_pair_at key y 0 out_first
             && variable_pair_at key y (-1) out_second && guard_copy key x y event.guard ->true
         | _->false)
      | _->false in
    let gate_patterns (event:event) =
      match List.concat_map(fun arc->singleton_terms arc.inscription)event.inputs,
            List.concat_map(fun arc->singleton_terms arc.inscription)event.outputs with
      | [first;second],[out_first;out_second]->
        (match first.value,second.value,out_first.value,out_second.value with
         | Tuple [|{value=Constant 0;_};{value=Variable x;_}|],
           Tuple [|{value=Constant last;_};{value=Variable y;_}|],
           Tuple [|{value=Constant 0;_};{value=Shift({value=Variable sx;_},1);_}|],
           Tuple [|{value=Constant last2;_};{value=Variable sy;_}|]
           when last=n-1 && last2=last && x=y && sx=x && sy=x && event.guard=True ->true
         | _->false)
      | _->false in
    let copy_index=ref None and gate_index=ref None in
    Array.iteri(fun event_index (event:event)->
      if copy_patterns event then copy_index:=Some event_index;
      if gate_patterns event then gate_index:=Some event_index)model.events;
    (match !copy_index,!gate_index with Some copy,Some gate when copy<>gate->
      let width=Z.numbits(Z.of_int(n-1)) in
      if Z.gt (Z.of_int(2*n*width)) Config.symbolic_variable_limit then None else
      Some(n,width,copy,gate)
    | _->None)
  | _->None

let eligible model coordinates = Option.is_some(classify model coordinates)

let all xs=match xs with []->B.t | _->B.conj xs
let any xs=match xs with []->B.f | _->B.disj xs
let same_bits left right=all(List.map2 B.equal_var (Array.to_list left)(Array.to_list right))
let constant_bits bits value=all(Array.to_list(Array.mapi(fun bit variable->
  B.assertvar variable (value land (1 lsl bit)<>0))bits))
let different_bits left right=B.not'(same_bits left right)
let iff a b=(a &&& b) ||| (B.not' a &&& B.not' b)

let le bits bound =
  let less=ref B.f and equal=ref B.t in
  for bit=Array.length bits-1 downto 0 do
    let value=B.asserttrue bits.(bit) in
    if bound land (1 lsl bit)<>0 then less:= !less ||| (!equal &&& B.not' value);
    equal:= !equal &&& (if bound land (1 lsl bit)<>0 then value else B.not' value)
  done;
  !less ||| !equal

let image ~check layout states relation written =
  check();
  let written_current=List.concat_map(fun index->Array.to_list layout.current.(index))written in
  let written_next=List.concat_map(fun index->Array.to_list layout.next.(index))written in
  let quantified=B.VarsSet.from_list written_current in
  let rename=List.map2(fun source target->source,target)
      written_next written_current
      |> B.VarsMap.from_list in
  B.and_exists_flip quantified rename states relation

let copy_group_relation layout parity =
  let pieces=ref [] and written=ref [] in
  for index=1 to layout.places-1 do
    if index mod 2=parity then begin
      let old=layout.current.(index) and previous=layout.current.(index-1)
      and target=layout.next.(index) in
      let unchanged=same_bits target old in
      let copied=different_bits old previous &&& same_bits target previous in
      pieces:=(unchanged ||| copied)::!pieces;
      written:=index::!written
    end
  done;
  all !pieces,List.rev !written

let increment_relation old target maximum =
  let carry=ref B.t and sums=Array.make(Array.length old) B.f in
  for bit=0 to Array.length old-1 do
    let value=B.asserttrue old.(bit) in
    sums.(bit)<-iff value !carry |> B.not';
    carry:=value &&& !carry
  done;
  let ordinary=all(List.map2(fun variable sum->iff (B.asserttrue variable) sum)
      (Array.to_list target)(Array.to_list sums)) in
  let wrap=constant_bits old maximum in
  let zero=all(Array.to_list(Array.map B.assertfalse target)) in
  (wrap &&& zero) ||| (B.not' wrap &&& ordinary)

let gate_relation layout =
  let old=layout.current and target=layout.next in
  same_bits old.(0) old.(layout.places-1)
  &&& increment_relation old.(0) target.(0) (layout.places-1)

let check_memory ~memory ~check =
  let budget=memory/(Sys.word_size/8) in
  let control=Gc.get() in
  Gc.set{control with minor_heap_size=min (8*1024*1024/(Sys.word_size/8))
    (max control.minor_heap_size (budget/4096));major_heap_increment=8*1024*1024;
    space_overhead=60;max_overhead=100};
  let next_gc=ref 0. in
  fun()->
    check();
    let now=Unix.gettimeofday() in
    if now>= !next_gc then begin
      next_gc:=now+.1.;
      let stats=Gc.quick_stat() in
      if stats.heap_words>=budget-budget/4 then begin
        Gc.full_major();
        if (Gc.stat()).heap_words>=budget-budget/4 then Gc.compact();
        if (Gc.stat()).live_words>=budget-budget/10 then raise Out_of_memory
      end
    end

let state_space ~check ~memory ~progress (model:Color.t) coordinates =
  match classify model coordinates with
  | None->None
  | Some(places,width,_,_)->
    let check=check_memory ~memory ~check in
    let current=vars width places false and next=vars width places true in
    let layout={places;width;current;next;
      state_vars=Array.to_list current|>List.concat_map Array.to_list} in
    let initial=ref B.t in
    Array.iter(fun (place:place)->
      let seen=Array.make places false in
      Int_map.iter(fun rank amount->
        check();
        if not(Z.equal amount Z.one) then invalid_arg "symbolic colored state requires unit tokens";
        let key=rank/places in
        let payload=rank mod places in
        if key<0 || key>=places || seen.(key) then invalid_arg "invalid functional initial marking";
        seen.(key)<-true;
        initial:= !initial &&& constant_bits current.(key) payload)place.initial;
      if Array.exists not seen then invalid_arg "incomplete functional initial marking")model.places;
    let even_relation,even_written=copy_group_relation layout 0 in
    let odd_relation,odd_written=copy_group_relation layout 1 in
    let gate=gate_relation layout in
    let reached=ref !initial and rounds=ref 0 and done_=ref false in
    while not !done_ do
      check();incr rounds;
      let changed=ref false in
      let close relation written =
        let image=image ~check layout !reached relation written in
        let expanded= !reached ||| image in
        if not(B.equals expanded !reached) then begin reached:=expanded;changed:=true end in
      close even_relation even_written;
      close odd_relation odd_written;
      close gate [0];
      if !rounds=1 || !rounds land 15=0 then progress (!rounds);
      done_:=not !changed
    done;
    let count=B.count_exact layout.state_vars !reached |> Z.of_string in
    Some(count, !rounds, B.count_nodes !reached)
