open Model

type marking = { bags:tokens array; hash:int }

let rec required_atoms acc = function
  | Number(weight,value) when singleton value && Z.sign weight>0->(weight,value)::acc
  | Add terms->List.fold_left required_atoms acc terms
  | Number _ | Subtract _->acc

let rec match_value env expression rank accept =
  match expression.value with
  | Constant value->if rank=value then accept()
  | Variable v->
    let old=env.(v) in
    if old=rank then accept()
    else if old<0 then begin env.(v)<-rank;accept();env.(v)<-old end
  | Shift(arg,delta)->match_value env arg (shift expression.sort rank (-delta)) accept
  | Tuple fields->
    let ranks=decode (Array.map(fun (field:expression)->field.sort)fields)rank in
    let rec bind i =
      if i=Array.length fields then accept()
      else match_value env fields.(i) ranks.(i) (fun()->bind(i+1)) in
    bind 0
  | All | Subset _ | Alternatives _->invalid_arg "cannot bind a set as a single token"

(* Product ranks are lexicographic. Once an input binds a coordinate,
   later inputs can restrict their search to a prefix interval. *)
let interval ~check env expression =
  let known value=Bindings.is_bound env value in
  if known expression then
    let rank=scalar ~check env expression in rank,rank+1
  else match expression.value with
    | Tuple fields->
      let rec prefix i rank size =
        if i=Array.length fields || not(known fields.(i)) then rank*size,(rank+1)*size
        else
          let field=fields.(i) in
          prefix (i+1) (rank*field.sort.size+scalar ~check env field) (size/field.sort.size) in
      prefix 0 0 expression.sort.size
    | _->0,expression.sort.size

type event_plan = {
  event:event;
  required:(int * Z.t * expression) list;
  search:Bindings.search;
}

let prepare ?(check=ignore) model =
  Array.map(fun event->
      check();
      let required=List.concat_map(fun arc->
          List.rev_map(fun (weight,expression)->arc.place,weight,expression)
            (required_atoms [] arc.inscription))event.inputs in
      {event;required;search=Bindings.prepare ~check model event})model.events

let token_hash place rank count =
  if Z.sign count=0 then 0 else Hashtbl.hash (place,rank,Z.hash count)

let of_bags bags =
  let hash=ref 0 in
  Array.iteri(fun p->Int_map.iter(fun rank count->hash:= !hash lxor token_hash p rank count))bags;
  {bags;hash= !hash}

let initial model = of_bags (Array.map(fun (p:place)->p.initial)model.places)

let enabled marking pre =
  Int_map.for_all(fun place demand->
      Int_map.for_all(fun rank needed->
          match Int_map.find_opt rank marking.bags.(place) with
          | Some n->Z.geq n needed
          | None->false)demand)pre

let successor marking pre post =
  if not(enabled marking pre) then None else
    let bags=Array.copy marking.bags and hash=ref marking.hash in
    let adjust p rank delta =
      let old=Int_map.find_opt rank bags.(p) |> Option.value ~default:Z.zero in
      let count=Z.add old delta in
      hash:= !hash lxor token_hash p rank old lxor token_hash p rank count;
      bags.(p)<-if Z.sign count=0 then Int_map.remove rank bags.(p) else Int_map.add rank count bags.(p) in
    Int_map.iter(fun p->Int_map.iter(fun rank weight->adjust p rank (Z.neg weight)))pre;
    Int_map.iter(fun p->Int_map.iter(adjust p))post;
    Some {bags;hash= !hash}

let each_binding ~check model plan marking emit =
  let env=Array.make (Array.length model.variables) (-1) in
  let rec join = function
    | []->Bindings.complete ~check plan.search env emit
    | (p,weight,expression)::rest->
      let first,last=interval ~check env expression in
      let rec scan seq=match seq() with
        | Seq.Nil->()
        | Seq.Cons((rank,n),next) when rank<last->
          check();
          if Z.geq n weight then
            match_value env expression rank (fun()->if Bindings.possible ~check env plan.event.guard then join rest);
          scan next
        | Seq.Cons _->() in
      scan(Int_map.to_seq_from first marking.bags.(p)) in
  join plan.required

let each_firing ~check model plan marking emit =
  each_binding ~check model plan marking (fun env->
      let pre=Bindings.bags ~check env plan.event.inputs in
      let post=Bindings.bags ~check env plan.event.outputs in
      Option.iter(fun next->emit env next)(successor marking pre post))

let each_successor ~check model plan marking emit =
  each_firing ~check model plan marking (fun _ next->emit next)

let token_total marking p=Int_map.fold(fun _ n sum->Z.add sum n)marking.bags.(p) Z.zero

let functional_coordinates ~check model =
  (* A coordinate qualifies when the initial marking is a total function of
     that coordinate and every firing preserves its multiset of keys. *)
  let preserves index field (event:event) =
    let project arcs =
      let rec terms acc = function
        | Number(weight,{value=Tuple fields;_}) when singleton fields.(field)->
          let key=fields.(field) in
          let old=List.assoc_opt key acc |> Option.value ~default:Z.zero in
          let rest=List.remove_assoc key acc in
          let next=Z.add weight old in
          if Z.sign next=0 then rest else (key,next)::rest
        | Add ms->List.fold_left terms acc ms
        | _->raise Exit in
      List.fold_left(fun acc arc->if arc.place=index then terms acc arc.inscription else acc)[]arcs
      |> List.sort compare in
    check();
    try project event.inputs=project event.outputs with Exit->false in
  Array.to_list(Array.mapi(fun p (place:place)->
      let coordinate=match place.sort.domain with
        | Product fields->
          let rec find i stride =
            if i<0 then None else
            let size=fields.(i).size in
            if Int_map.cardinal place.initial=size then begin
              let keys=ref Int_set.empty in
              if Int_map.for_all(fun rank weight->
                  let key=rank/stride mod size in
                  if not(Z.equal weight Z.one) || Int_set.mem key !keys then false
                  else (keys:=Int_set.add key !keys;true))place.initial &&
                Array.for_all(preserves p i)model.events then Some i
              else find (i-1) (stride*size)
            end else find (i-1) (stride*size) in
          find (Array.length fields-1) 1
        | _->None in
      Option.map(fun field->p,field)coordinate)model.places)
  |> List.filter_map Fun.id

module States = Hashtbl.Make(struct
    type t=marking
    let equal a b=Array.for_all2 (Int_map.equal Z.equal) a.bags b.bags
    let hash marking=marking.hash
  end)

let explore ~check ~memory ~progress ~pack ~unpack ~add_new model =
  let plans=prepare ~check model in
  let pending=Queue.create() and count=ref 0 in
  let limit=memory / (Sys.word_size/8) / 4 * 3 in
  let add marking =
    let state=pack marking in
    if add_new state then begin
      if !count land 1023=0 && (Gc.quick_stat()).heap_words>limit then begin
        Gc.full_major();
        if (Gc.stat()).live_words>limit then raise Out_of_memory
      end;
      Queue.push state pending;
      incr count;
      if (!count-1) land 8191=0 then progress !count
    end in
  add(initial model);
  let deadlocks=ref 0 in
  while not(Queue.is_empty pending) do
    check();
    let marking=unpack(Queue.pop pending) in
    let enabled=ref false in
    Array.iter(fun plan->each_successor ~check model plan marking
        (fun next->enabled:=true;add next))plans;
    if not !enabled then incr deadlocks
  done;
  !count,!deadlocks

let state_space ~check ~memory ~progress model =
  let visited=States.create 128 in
  let add_new state =
    if States.mem visited state then false
    else (States.add visited state ();true) in
  explore ~check ~memory ~progress ~pack:Fun.id ~unpack:Fun.id ~add_new model
