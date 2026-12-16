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
  parametric:Parametric.event option;
  projected:(Bindings.search * (int * Z.t * expression) list) option;
}

let prepare ?(check=ignore) model =
  Array.map(fun event->
      check();
      let required=List.concat_map(fun arc->
          List.rev_map(fun (weight,expression)->arc.place,weight,expression)
            (required_atoms [] arc.inscription))event.inputs in
      let parametric=Parametric.compile event in
      let projected=Option.bind parametric (fun plan ->
        let writes=List.fold_left Parametric.term_variables Int_set.empty (plan.consume@plan.produce) in
        let variables=List.filter (fun v->Int_set.mem v writes) event.variables in
        if variables=event.variables then None else
        let required=List.filter(fun (_,_,color)->
          Int_set.subset (Parametric.expressions Int_set.empty color) writes)required in
        Some(Bindings.prepare ~check model {event with variables},required)) in
      {event;required;search=Bindings.prepare ~check model event;parametric;projected})model.events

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

let binding_range ~check model plan marking =
  match plan.required with
  | (p,_,expression)::_ ->
    let first,last=interval ~check (Array.make (Array.length model.variables) (-1)) expression in
    (match Int_map.find_first_opt(fun rank->rank>=first)marking.bags.(p),
           Int_map.find_last_opt(fun rank->rank<last)marking.bags.(p) with
     | Some(low,_),Some(high,_) when low<=high->low,high+1
     | _->0,0)
  | [] ->
    (match plan.search.ordered with v::_->v.lower,v.upper | []->0,0)

let join_bindings ?range ?(partial=false) ?reservations ~check plan marking env search required emit =
  let rec join ?range = function
    | []->Bindings.complete ?range ~partial ~check search env emit
    | (p,weight,expression)::rest->
      let first,last=interval ~check env expression in
      let first,last=match range with
        | None->first,last
        | Some(low,high)->max low first,min high last in
      let rec scan seq=match seq() with
        | Seq.Nil->()
        | Seq.Cons((rank,n),next) when rank<last->
          check();
          let descend () =
            match_value env expression rank (fun()->if Bindings.possible ~check env plan.event.guard then join rest) in
          (match reservations with
           | None->if Z.geq n weight then descend ()
           | Some used->
             (* These atoms are positive singleton terms of the demand.
                A binding cannot reuse tokens reserved by an earlier atom. *)
             let key=p,rank in
             let previous=Hashtbl.find_opt used key in
             let total=Z.add weight (Option.value ~default:Z.zero previous) in
             if Z.geq n total then begin
               Hashtbl.replace used key total;
               descend ();
               match previous with
               | None->Hashtbl.remove used key
               | Some n->Hashtbl.replace used key n
             end);
          scan next
        | Seq.Cons _->() in
      scan(Int_map.to_seq_from first marking.bags.(p)) in
  join ?range required

let each_binding ?range ?reservations ~check model plan marking emit =
  let env=Array.make (Array.length model.variables) (-1) in
  join_bindings ?range ?reservations ~check plan marking env plan.search plan.required emit

let each_firing_with_reservations ?(accept=fun _->true) reservations ~check model plan marking emit =
  each_binding ?reservations ~check model plan marking (fun env->
    if accept env then begin
      let pre=Bindings.bags ~check env plan.event.inputs in
      let post=Bindings.bags ~check env plan.event.outputs in
      Option.iter(fun next->emit env next)(successor marking pre post)
    end)

let each_firing ~check model plan marking emit =
  each_firing_with_reservations None ~check model plan marking emit

let first_firing ~check model plan marking =
  let exception Found of int array * marking in
  try
    each_firing_with_reservations (Some(Hashtbl.create 16)) ~check model plan marking
      (fun env next->raise(Found(Array.copy env,next)));
    None
  with Found(env,next)->Some(env,next)

let each_successor ~check model plan marking emit =
  each_firing ~check model plan marking (fun _ next->emit next)

let each_projected_matching_firing ~accept ~check model plan marking emit =
  match plan.parametric,plan.projected with
  | Some event,Some (search,required) ->
    let env=Array.make (Array.length model.variables) (-1) in
    join_bindings ~partial:true ~check plan marking env search required (fun env->
      if accept env then begin
      let exception Found of int array * marking in
      let witness=
        try
          join_bindings ~check plan marking (Array.copy env) plan.search plan.required (fun env->
            let demand=Parametric.visit ~check env event.demand in
            if enabled marking demand then
              let before=Parametric.visit ~check env event.consume
              and after=Parametric.visit ~check env event.produce in
              match successor marking before after with
              | Some next -> raise (Found(Array.copy env,next))
              | None -> assert false);
          None
        with Found(env,next)->Some(env,next) in
        Option.iter(fun (env,next)->emit env next)witness
      end)
  | _ -> each_firing_with_reservations ~accept None ~check model plan marking emit

let each_projected_firing ~check model plan marking emit =
  each_projected_matching_firing ~accept:(fun _->true) ~check model plan marking emit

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

(* Exact StateSpace exploration for nets whose places each hold one token per
   certified product coordinate. Store payload coordinates in a packed string:
   a dense array of OCaml integers wastes most of each word when payload domains
   are small. *)
type functional_marking = { bits:string; functional_hash:int }

type functional_place = {
  field:int;
  key_count:int;
  stride:int;
  payload_width:int;
  base_bit:int;
}

let functional_hash place key rank = Hashtbl.hash(place,key,rank)

let coordinate_info (place:place) field =
  match place.sort.domain with
  | Product dimensions when field>=0 && field<Array.length dimensions ->
    let stride=ref 1 in
    for i=field+1 to Array.length dimensions-1 do
      stride:= !stride*dimensions.(i).size
    done;
    dimensions.(field).size,!stride
  | _->invalid_arg "Simulation.functional_state_space: expected a product coordinate"

let functional_layout ~check model coordinates =
  let fields=Array.make(Array.length model.places)(-1) in
  List.iter(fun(place,field)->
    check();
    if place<0 || place>=Array.length model.places || fields.(place)>=0 then
      invalid_arg "Simulation.functional_state_space: invalid coordinate certificate";
    fields.(place)<-field)coordinates;
  if Array.exists((=)(-1))fields then
    invalid_arg "Simulation.functional_state_space: every place needs a functional coordinate";
  let total_bits=ref 0 in
  let layout=Array.mapi(fun p (place:place)->
    let field=fields.(p) in
    let key_count,stride=coordinate_info place field in
    let payload_count=place.sort.size/key_count in
    let payload_width=if payload_count<=1 then 0 else Z.numbits(Z.of_int(payload_count-1)) in
    let info={field;key_count;stride;payload_width;base_bit= !total_bits} in
    total_bits:= !total_bits+key_count*payload_width;
    info)model.places in
  let bits=Bytes.make ((!total_bits+7)/8) '\000' in
  let hash=ref 0 in
  Array.iteri(fun p (place:place)->
    let info=layout.(p) in
    let slots=Array.make info.key_count false in
    Int_map.iter(fun rank amount->
      check();
      if not(Z.equal amount Z.one) then
        invalid_arg "Simulation.functional_state_space: initial coordinate is not a function";
      let key=rank/info.stride mod info.key_count in
      if slots.(key) then
        invalid_arg "Simulation.functional_state_space: duplicate initial coordinate";
      slots.(key)<-true;
      let payload=(rank/(info.key_count*info.stride))*info.stride+rank mod info.stride in
      let offset=info.base_bit+key*info.payload_width in
      for bit=0 to info.payload_width-1 do
        if payload land (1 lsl bit)<>0 then begin
          let byte=(offset+bit)/8 and shift=(offset+bit) mod 8 in
          Bytes.set bits byte (Char.chr(Char.code(Bytes.get bits byte) lor (1 lsl shift)))
        end
      done;
      hash:= !hash lxor functional_hash p key payload)place.initial;
    if Array.exists not slots then
      invalid_arg "Simulation.functional_state_space: initial coordinate is incomplete")model.places;
  layout,Bytes.unsafe_to_string bits,!hash

let read_payload bits info key =
  let offset=info.base_bit+key*info.payload_width in
  let value=ref 0 in
  for bit=0 to info.payload_width-1 do
    let byte=(offset+bit)/8 and shift=(offset+bit) mod 8 in
    if Char.code bits.[byte] land (1 lsl shift)<>0 then value:= !value lor (1 lsl bit)
  done;
  !value

let write_payload bits info key value =
  let offset=info.base_bit+key*info.payload_width in
  for bit=0 to info.payload_width-1 do
    let byte=(offset+bit)/8 and shift=(offset+bit) mod 8 in
    let old=Char.code(Bytes.get bits byte) in
    let mask=1 lsl shift in
    let next=if value land (1 lsl bit)<>0 then old lor mask else old land (lnot mask) in
    Bytes.set bits byte (Char.chr next)
  done

let full_rank info payload key =
  ((payload/info.stride*info.key_count+key)*info.stride)+(payload mod info.stride)

let functional_bindings ~check model layout (marking:functional_marking) plan emit =
  let env=Array.make(Array.length model.variables)(-1) in
  let candidate_keys place expression =
    let info=layout.(place) in
    let field=info.field in
    match expression.value with
    | Tuple parts when field<Array.length parts && Bindings.is_bound env parts.(field)->
      let key=scalar ~check env parts.(field) in
      if key<0 || key>=info.key_count then [] else [key]
    | _->List.init info.key_count Fun.id in
  let rec join = function
    | []->Bindings.complete ~check plan.search env emit
    | (place,weight,expression)::rest->
      if Z.gt weight Z.one then () else
      List.iter(fun key->
        check();
        let info=layout.(place) in
        let rank=full_rank info (read_payload marking.bits info key) key in
        match_value env expression rank
          (fun()->if Bindings.possible ~check env plan.event.guard then join rest))
        (candidate_keys place expression) in
  join plan.required

let functional_successor ~check layout marking env plan =
  let pre=Bindings.bags ~check env plan.event.inputs in
  let post=Bindings.bags ~check env plan.event.outputs in
  let changes=Hashtbl.create 8 in
  let touch place key =
    match Hashtbl.find_opt changes (place,key) with
    | Some value->value
    | None->let info=layout.(place) in
      let payload=read_payload marking.bits info key in
      let value=Some payload in Hashtbl.add changes (place,key) value;value in
  let adjust sign bags =
    let valid=ref true in
    Int_map.iter(fun place tokens->Int_map.iter(fun rank weight->
      check();
      let info=layout.(place) in
      let key=rank/info.stride mod info.key_count in
      if not(Z.equal weight Z.one) then valid:=false else begin
        let current=touch place key in
        let current_rank=Option.map(fun payload->full_rank info payload key) current in
        if sign<0 then begin
          if current_rank=Some rank then Hashtbl.replace changes (place,key) None
          else valid:=false
        end else begin
          if current=None then begin
            let payload=(rank/(info.key_count*info.stride))*info.stride+rank mod info.stride in
            Hashtbl.replace changes (place,key) (Some payload)
          end
          else valid:=false
        end
      end)tokens)bags;
    !valid in
  if not(adjust (-1) pre) || not(adjust 1 post) then None
  else
    let valid=Hashtbl.fold(fun _ value ok->ok && Option.is_some value)changes true in
    if not valid then None else
    let bits=Bytes.of_string marking.bits in
    let hash=Hashtbl.fold(fun(place,key) value hash->
      let info=layout.(place) in
      let before=read_payload marking.bits info key and after=Option.get value in
      write_payload bits info key after;
      hash lxor functional_hash place key before lxor functional_hash place key after)changes
        marking.functional_hash in
    Some{bits=Bytes.unsafe_to_string bits;functional_hash=hash}

module Functional_states = Hashtbl.Make(struct
  type t=functional_marking
  let equal a b=String.equal a.bits b.bits
  let hash state=state.functional_hash
end)

let functional_state_space ~check ~memory ~progress model coordinates =
  let layout,bits,functional_hash=functional_layout ~check model coordinates in
  let initial={bits;functional_hash} in
  let plans=prepare ~check model in
  let visited=Functional_states.create 128 in
  let pending=Queue.create() and count=ref 0 and deadlocks=ref 0 in
  let limit=memory/(Sys.word_size/8)/4*3 in
  let add state=
    if not(Functional_states.mem visited state) then begin
      Functional_states.add visited state ();
      Queue.push state pending;
      incr count;
      if !count land 1023=0 && (Gc.quick_stat()).heap_words>limit then begin
        Gc.full_major();
        if (Gc.stat()).live_words>limit then raise Out_of_memory
      end;
      if (!count-1) land 8191=0 then progress !count
    end in
  add initial;
  while not(Queue.is_empty pending) do
    check();
    let marking=Queue.pop pending and enabled=ref false in
    Array.iter(fun plan->
      functional_bindings ~check model layout marking plan (fun env->
        match functional_successor ~check layout marking env plan with
        | None->()
        | Some next->enabled:=true;add next))plans;
    if not !enabled then incr deadlocks
  done;
  !count,!deadlocks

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
