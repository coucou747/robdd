module Model = Colored_pnml.Model
module P = Colored_pnml.Parametric
module M = Model.Int_map
module I = Model.Int_set
module Simulation = Colored_pnml.Simulation

exception Unsupported of string
exception Budget

module Make (B : sig
  include Robdds.Intf.S with type var = int
  val with_native_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
end) = struct
module S = Symbolic.Make(B)
open B
open Model

let require condition message = if not condition then raise (Unsupported message)

type storage = Fixed of tokens | Packed of int | Counters
type field = { ranks : int array; capacity : Z.t; packed : bool; old : int array; next : int array }
type place = { storage : storage; fields : field array }
type layout = { places : place array; bits : int; bounds : Z.t option array }

let layout ~check model events aggregate =
  let global=Colored_capacity.global ~check aggregate in
  let projected=Colored_capacity.project ~check model events in
  let bits=ref 0 in
  let places=Array.mapi(fun p (place:Model.place)->
    check();
    let make capacity packed first size =
      check();
      let width=Z.numbits capacity in
      require (width <= 5000 - !bits) "colored state layout exceeds its variable budget";
      let ranks=Array.init size (fun i->first+i) in
      let old=Array.init width (fun bit->2*(!bits+bit)) in
      bits:= !bits+width;
      {ranks;capacity;packed;old;next=Array.map ((+) 1) old} in
    if Model.constant_marking model p || global.(p)=Some Z.zero || projected.(p)=Some Z.zero then
      {storage=Fixed place.initial;fields=[||]}
    else if global.(p)=Some Z.one then
      {storage=Packed place.sort.size;fields=[|make (Z.of_int place.sort.size) true 0 place.sort.size|]}
    else match place.sort.domain,projected.(p) with
    | Product fields,Some cap when Z.leq cap Z.one ->
      let keys=fields.(0).size in
      let stride=place.sort.size/keys in
      require (keys<=5000 && stride<=20_000) "colored keyed place exceeds its layout budget";
      {storage=Packed stride;fields=Array.init keys (fun i->make (Z.of_int stride) true (i*stride) stride)}
    | _->
      let upper=match global.(p),projected.(p) with
        | Some a,Some b->Z.min a b | Some a,None|None,Some a->a
        | None,None->raise (Unsupported ("no token bound for "^place.id)) in
      require (Z.sign upper>0 && place.sort.size<=5000) "colored counters exceed their layout budget";
      {storage=Counters;fields=Array.init place.sort.size (fun rank->make upper false rank 1)}
  )model.places in
  {places;bits= !bits;bounds=global}

let bits variables=Array.map asserttrue variables
let width n=Z.numbits n
let compare_bits left right =
  let get a i=if i<Array.length a then a.(i) else f in
  let less=ref f and equal=ref t in
  for i=max (Array.length left) (Array.length right)-1 downto 0 do
    let a=get left i and b=get right i in
    less:= !less ||| (!equal &&& not' a &&& b);
    equal:= !equal &&& ((a &&& b) ||| (not' a &&& not' b))
  done;
  !less,!equal

let equals_number registers value =
  if Z.sign value<0 || Z.numbits value>Array.length registers then f else
  Array.mapi(fun i bit->if Z.testbit value i then bit else not' bit)registers |> Array.to_list |> S.Arithmetic.all

let get (place:place) rank =
  match place.storage with
  | Fixed _->None
  | Counters->Some(place.fields.(rank),0)
  | Packed stride->Some(place.fields.(rank/stride),rank mod stride+1)

let tokens next place rank =
  match get place rank,place.storage with
  | None,Fixed values->
    let n=Option.value ~default:Z.zero (M.find_opt rank values) in
    S.Arithmetic.constant_bits (width n) n,n
  | Some(field,code),_->
    let regs=bits (if next then field.next else field.old) in
    if field.packed then [|equals_number regs (Z.of_int code)|],Z.one else regs,field.capacity
  | _->assert false

let field_variables next field = Array.to_list (if next then field.next else field.old)

let initialize (model:Model.t) layout =
  Array.mapi(fun p (colored:Model.place)->
    Array.to_list(Array.map(fun field->
      let value=Array.fold_left(fun n rank->
        match M.find_opt rank colored.initial with
        | None->n
        | Some value when not field.packed->value
        | Some value->
          require (Z.equal n Z.zero && Z.equal value Z.one) "initial marking violates colored encoding";
          Z.of_int(rank-field.ranks.(0)+1))Z.zero field.ranks in
      equals_number (bits field.old) value)layout.places.(p).fields))model.places
  |> Array.to_list |> List.concat |> S.Arithmetic.all

let add (a,upper_a) (b,upper_b) =
  let upper=Z.add upper_a upper_b in
  S.Arithmetic.add_bits (width upper) a b f,upper

let projection_variables (place:place) (expression:expression) =
  let values= match place.storage,expression.value with
    | Fixed _,_ -> []
    | Packed _,_ when Array.length place.fields=1 -> []
    | Packed _,Tuple fields -> [fields.(0)]
    | _,_ -> [expression] in
  List.fold_left P.expressions I.empty values

let partition ~check (model:Model.t) layout (event:P.event) env =
  let registers=Array.make (Array.length model.variables) [||] in
  let cursor=ref (2*layout.bits) in
  List.iter(fun v->if env.(v)<0 then begin
    registers.(v)<-Array.init(width(Z.of_int(model.variables.(v).size-1)))(fun _->
      let index= !cursor in incr cursor;index)
  end)event.original.variables;
  require (!cursor<=10_000) "colored relation exceeds its variable budget";
  let selectors variables =
    I.fold(fun v acc->Array.to_list registers.(v)@acc)variables [] in
  let cache=Hashtbl.create 32 in
  let rec occurrences (color:expression) rank =
    match color.value with
    | Constant n->if n=rank then [t] else []
    | Variable v->
      if env.(v)>=0 then (if env.(v)=rank then [t] else [])
      else [equals_number (bits registers.(v)) (Z.of_int rank)]
    | Shift(arg,d)->occurrences arg (shift color.sort rank (-d))
    | Tuple fields->
      let ranks=decode (Array.map(fun (field:expression)->field.sort)fields)rank in
      Array.fold_left (fun partial (i,field)->
        List.concat_map(fun a->List.map(fun b->a &&& b)(occurrences field ranks.(i)))partial)
        [t] (Array.mapi(fun i field->i,field)fields)
    | All->[t]
    | Subset ranks->List.filter_map(fun n->if n=rank then Some t else None)ranks
    | Alternatives values->List.concat_map(fun value->occurrences value rank)values in
  let matches color rank =
    match Hashtbl.find_opt cache (color,rank) with
    | Some found->found
    | None->
      check();
      let found=List.filter(fun value->not(equals value f))(occurrences color rank) in
      Hashtbl.add cache (color,rank) found;found in
  let scalar offset (expression:expression) =
    let size=expression.sort.size in
    let width=width(Z.add offset (Z.of_int(size-1))) in
    match expression.value with
    | Variable v when Z.equal offset Z.zero && env.(v)<0->bits registers.(v)
    | _ when Colored_pnml.Bindings.is_bound env expression->
      S.Arithmetic.constant_bits width (Z.add offset (Z.of_int(Model.scalar ~check env expression)))
    | _->
      require (size<=20_000) "guard color expression exceeds compilation budget";
      let digits=Array.make width f in
      for rank=0 to size-1 do
        let code=Z.add offset (Z.of_int rank) in
        let condition=S.Arithmetic.any(matches expression rank) in
        Array.iteri(fun i value->if Z.testbit code i then digits.(i)<-value ||| condition)digits
      done;
      digits in
  let rec guard = function
    | True->t
    | And terms->List.map guard terms |> S.Arithmetic.all
    | Or terms->List.map guard terms |> S.Arithmetic.any
    | Compare(op,left,right)->
      let offset (expr:expression)=match expr.sort.domain with Range(start,_)->start | _->Z.zero in
      let minimum=Z.min (offset left) (offset right) in
      let lhs=scalar (Z.sub (offset left) minimum) left
      and rhs=scalar (Z.sub (offset right) minimum) right in
      let less,equal=compare_bits lhs rhs in
      match op with
      | Eq->equal | Ne->not' equal | Lt->less | Le->less ||| equal
      | Gt->not'(less ||| equal) | Ge->not' less in
  let counts terms =
    List.fold_left(fun places (term:P.term)->
      let term_vars=P.term_variables I.empty term in
      let next=Option.value ~default:M.empty (M.find_opt term.place places) in
      let first,last=if Model.singleton term.color then Simulation.interval ~check env term.color
        else 0,term.color.sort.size in
      require (last-first<=20_000) "arc color expression exceeds compilation budget";
      let values=ref next in
      for rank=first to last-1 do
        match matches term.color rank with
        | [] -> ()
        | choices ->
          let count=List.fold_left(fun total choice->
            let value=Array.map(fun bit->if equals bit t then choice else f)
                (S.Arithmetic.constant_bits (width term.weight) term.weight) in
            add total (value,term.weight)) ([||],Z.zero) choices in
          let combined=match M.find_opt rank !values with
            | None->count,term_vars
            | Some(previous,vars)->add previous count,I.union vars term_vars in
          values:=M.add rank combined !values
      done;
      M.add term.place !values places) M.empty terms in
  let zero=([||],Z.zero),I.empty in
  let rank_count places p rank=
    Option.bind (M.find_opt p places) (M.find_opt rank) |> Option.value ~default:zero in
  (* Only transient color variables are eliminated here. Old state fields
     remain available for the relational product with the reachable set. *)
  let factors=ref [] in
  let add_factor support relation=factors:=(support,relation)::!factors in
  List.iter(fun v->
    if Array.length registers.(v)>0 then
      add_factor (Array.to_list registers.(v))
        (S.Arithmetic.bits_le (bits registers.(v)) (Z.of_int(model.variables.(v).size-1))))event.original.variables;
  add_factor (selectors (P.guard_variables I.empty event.original.guard)) (guard event.original.guard);
  let by_place=List.fold_left(fun groups (term:P.term)->
    M.update term.place (fun previous->Some(term::Option.value ~default:[] previous))groups)
    M.empty event.demand in
  M.iter(fun p terms->
    let place=layout.places.(p) in
    match terms with
    | [(term:P.term)] when Model.singleton term.color ->
      (* A single scalar input can select from the enabled colors directly. *)
      let first,last=Simulation.interval ~check env term.color in
      require (last-first<=20_000) "arc color expression exceeds compilation budget";
      let allowed=ref f in
      for rank=first to last-1 do
        let value,_=tokens false place rank in
        let enabled=not'(S.Arithmetic.bits_le value (Z.pred term.weight)) in
        if not(equals enabled f) then
          allowed:= !allowed ||| (enabled &&& S.Arithmetic.any(matches term.color rank))
      done;
      add_factor (selectors(P.term_variables I.empty term)) !allowed
    | _->
      M.iter(fun rank ((needed,_),variables)->
        let old,_=tokens false place rank in
        let less,_=compare_bits old needed in
        add_factor (selectors variables) (not' less))(M.find p (counts terms)))by_place;
  let consume=counts event.consume and produce=counts event.produce in
  let written=Hashtbl.create 8 in
  let fixed=Hashtbl.create 8 in
  let mark places=M.iter(fun p ranks->M.iter(fun rank _->
    match get layout.places.(p) rank with
    | None->Hashtbl.replace fixed (p,rank) ()
    | Some(field,_)->Hashtbl.replace written field.old.(0) (p,field))ranks)places in
  mark consume;mark produce;
  Hashtbl.to_seq_keys fixed |> List.of_seq |> List.sort compare |> List.iter(fun (p,rank)->
    let (left,_),vars_left=rank_count consume p rank
    and (right,_),vars_right=rank_count produce p rank in
    let _,equal=compare_bits left right in
    add_factor (selectors(I.union vars_left vars_right)) equal);
  let written=Hashtbl.to_seq_values written |> List.of_seq |> List.sort (fun (_,a) (_,b)->
    Int.compare a.old.(0) b.old.(0)) in
  List.iter(fun (p,field)->
    let place=layout.places.(p) in
    add_factor [] (S.Arithmetic.bits_le (bits field.next) field.capacity);
    Array.iter(fun rank->
      check();
      let old,stock=tokens false place rank and next,_=tokens true place rank in
      let (minus,consumed),vars_minus=rank_count consume p rank
      and (plus,produced),vars_plus=rank_count produce p rank in
      let length=width(Z.add stock (Z.add produced consumed)) in
      let sum=S.Arithmetic.add_bits length old plus f in
      let negative=Array.init length (fun i->if i<Array.length minus then not' minus.(i) else t) in
      let new_count=S.Arithmetic.add_bits length sum negative t in
      let _,equal=compare_bits next new_count in
      add_factor (selectors (I.union vars_minus vars_plus)) equal)field.ranks)written;
  let quantify=List.concat_map (fun v->Array.to_list registers.(v))event.original.variables in
  let factors=Array.of_list(List.rev !factors) in
  (* Eliminate selectors after their last occurrence without computing
     a Cartesian product of color values or building a global relation. *)
  let last=Hashtbl.create (List.length quantify) in
  Array.iteri(fun index (support,_)->List.iter(fun v->Hashtbl.replace last v index)support)factors;
  let relation=ref t in
  Array.iteri(fun index (support,factor)->
    check();
    if not(equals !relation f) then
      let quantified=List.filter(fun v->Hashtbl.find last v=index)support |> VarsSet.from_list in
      relation:=and_exists quantified !relation factor)factors;
  let old=List.concat_map(fun (_,field)->field_variables false field)written
  and next=List.concat_map(fun (_,field)->field_variables true field)written in
  VarsSet.from_list old,VarsMap.from_list(List.combine next old),!relation

let estimate_partitions (model:Model.t) layout events =
  Array.map(fun (event:P.event)->
    let variables=List.fold_left(fun all (term:P.term)->
      I.union all (projection_variables layout.places.(term.place) term.color))
      I.empty (event.consume@event.produce) |> I.elements in
    let estimate=List.fold_left (fun n v->Z.mul n (Z.of_int model.variables.(v).size))Z.one variables in
    variables,estimate)events

let with_compiled ~admit ~symbolic_writes ~check ~memory:_ ~progress
    (model:Model.t) aggregate run =
  B.with_native_operation_check ~check (fun ()->
    progress ~details:[] "certify_layout";
    let events=Array.map(fun event->match P.compile event with
      | Some plan->plan | None->raise(Unsupported "subtraction in colored arc inscription"))model.events in
    let layout=layout ~check model events aggregate in
    let partitions=estimate_partitions model layout events in
    let symbolic_templates=ref 0 in
    let partition_limit=20_000 in
    let per_template=Z.of_int(max 1 (partition_limit / max 1 (Array.length events))) in
    let partitions=Array.map(fun ((_,count) as partition)->
      if symbolic_writes && Z.gt count per_template then begin
        incr symbolic_templates;
        [],Z.one
      end else partition)partitions in
    let estimated=Array.fold_left(fun n (_,k)->Z.add n k)Z.zero partitions in
    require (Z.leq estimated (Z.of_int partition_limit)) "too many colored write partitions";
    let details=["variables",`Int layout.bits;"write_partition_upper_bound",`String(Z.to_string estimated);
      "transition_templates",`Int(Array.length events);
      "symbolic_write_templates",`Int !symbolic_templates;
      "packed_fields",`Int(Array.fold_left(fun n place->
        n+Array.fold_left(fun n field->n+Bool.to_int field.packed)0 place.fields)0 layout.places)] in
    progress ~details "prepare_partitions";
    admit ~bits:layout.bits ~partitions:estimated;
    let compiled=Array.mapi(fun i (event:P.event)->
      let variables,_=partitions.(i) in
      let search=Colored_pnml.Bindings.prepare ~check model {event.original with variables} in
      let results=ref [] in
      Colored_pnml.Bindings.complete ~partial:true ~check search (Array.make (Array.length model.variables) (-1))
        (fun env->let env=Array.copy env in
          results:=lazy(partition ~check model layout event env)::!results);
      List.rev !results)events in
    let initial=initialize model layout in
    run ~check ~details layout initial compiled)

let solve ?(admit=fun ~bits:_ ~partitions:_->()) ~check ~memory ~progress ~on_bound ~known
    (model:Model.t) aggregate queries =
  with_compiled ~admit ~symbolic_writes:false ~check ~memory ~progress model aggregate
    (fun ~check ~details layout initial compiled->
    let rounds=ref 0 in
    let reached=ref initial in
    let field_total place =
      match place.storage with
      | Fixed bag ->
        let total=M.fold(fun _ n sum->Z.add n sum)bag Z.zero in
        S.Arithmetic.constant_bits (width total) total,total
      | _ ->
        Array.fold_left(fun total field->
          let values=bits field.old in
          if field.packed then add total ([|not'(equals_number values Z.zero)|],Z.one)
          else add total (values,field.capacity))
          ([||],Z.zero)place.fields in
    let pending=List.filter_map(fun (id,places)->
      if List.mem_assoc id known then None else
      Some(id,places,lazy(List.fold_left(fun total p->add total (field_total layout.places.(p)))
        ([||],Z.zero)places),ref Z.zero))queries in
    let remaining=ref pending and answers=ref known in
    let observe ~complete states =
      remaining:=List.filter(fun (id,places,total,maximum)->
        let registers,capacity=Lazy.force total in
        let certified=List.fold_left(fun sum p->Option.bind sum(fun current->
          Option.map (Z.add current) layout.bounds.(p)))(Some Z.zero)places in
        let hi=ref(Option.fold ~none:capacity ~some:(Z.min capacity)certified) in
        while Z.lt !maximum !hi do
          check();
          let threshold=Z.succ(Z.div (Z.add !maximum !hi) (Z.of_int 2)) in
          if equals f (states &&& not'(S.Arithmetic.bits_le registers (Z.pred threshold))) then hi:=Z.pred threshold
          else maximum:=threshold
        done;
        if complete || certified=Some !maximum || Z.equal capacity !maximum then begin
          on_bound id !maximum;answers:=(id,!maximum)::!answers;false
        end else true)!remaining in
    observe ~complete:false initial;
    let stable=ref false in
    while not !stable && !remaining<>[] do
      incr rounds;
      progress ~details:(("round",`Int !rounds)::details) "symbolic_closure";
      let previous= !reached in
      Array.iter(fun family->List.iter(fun delayed->
        if !remaining<>[] then begin
          let source,rename,condition=Lazy.force delayed in
          let image=and_exists_flip source rename !reached condition in
          reached:= !reached ||| image
        end)family)compiled;
      stable:=equals previous !reached;
      observe ~complete:!stable !reached
    done;
    !answers,details)

let liveness ~check ~memory ~progress (model:Model.t) aggregate =
  with_compiled ~admit:(fun ~bits:_ ~partitions:_->()) ~symbolic_writes:true
    ~check ~memory ~progress model aggregate
    (fun ~check ~details _ initial compiled->
    let close ~step ~context advance initial =
      let rec loop round states =
        check();
        progress ~details:(("round",`Int round)::context @ details) step;
        let next=advance states in
        if equals states next then states else loop (round+1) next in
      loop 1 initial in
    let reached=close ~step:"symbolic_closure" ~context:[] (fun states->
      Array.fold_left(fun states family->
        List.fold_left(fun states delayed->
          check();
          let old,rename,condition=Lazy.force delayed in
          states ||| and_exists_flip old rename states condition)states family)states compiled
    )initial in
    let backward=Array.map(List.map(fun delayed->
      let _,rename,condition=Lazy.force delayed in
      let pairs=VarsMap.bindings rename in
      let next=VarsSet.from_list(List.map fst pairs) in
      let enter=VarsMap.from_list(List.map(fun (next,old)->old,next)pairs) in
      next,enter,condition))compiled in
    let non_live=Array.find_mapi(fun i family->
      check();
      let id=model.events.(i).id in
      let enabled=List.fold_left(fun states (next,_,condition)->
        check();
        states ||| and_exists next reached condition)f family in
      let can_enable=if equals enabled f || equals enabled reached then enabled else
        close ~step:"symbolic_liveness_preimage" ~context:["transition",`String id] (fun states->
          Array.fold_left(fun states family->
            List.fold_left(fun states (next,enter,condition)->
              check();
              let target=rename_variables enter states in
              states ||| (reached &&& and_exists next target condition))states family)states backward
        )enabled in
      if equals can_enable reached then None else Some id)backward in
    non_live,details)
end
