(* Compile a checked finite colored fragment into joins over marked tuples.
   A certified coordinate can index an optional payload instead of a bag. *)
module Int_map = Map.Make(Int)
module Int_set = Set.Make(Int)

type operand = Variable of int | Constant of int
type place = { id:string; sorts:int array; strides:int array; size:int; initial:int }
type arc = { place:int; pattern:operand array; weight:int }
type guard = { equal:bool; left:operand; right:operand }
type event = { id:string; inputs:arc list; outputs:arc list; guard:guard option; variables:int list }
type ground_binding = { template:int; code:int }
type binding_observation = (int * int * Z.t) list
type plan = {
  places:place array; events:event array; sizes:int array; variable_sorts:int array;
  color_names:string array array;
  anchor:int; coordinates:int array; projection_states:int; dense_slots:Z.t; payload_slots:Z.t;
  fixed_colors:Int_set.t array;
  observations:(string, binding_observation) Hashtbl.t;
}

let place_id (place : place) = place.id
let place_initial place = place.initial
let place_strides place = place.strides
let same_place_sorts plan a b = plan.places.(a).sorts = plan.places.(b).sorts
let arc_place arc = arc.place
let arc_weight arc = arc.weight
let event_id event = event.id
let inputs event = event.inputs
let outputs event = event.outputs
let places plan = plan.places
let events plan = plan.events
let without_events plan dead =
  let events=Array.to_list plan.events |> List.filter(fun event->not(dead event.id)) |> Array.of_list in
  {plan with events}
let coordinates plan = plan.coordinates
let anchor_size plan = plan.sizes.(plan.anchor)
let projection_states plan = plan.projection_states
let dense_slots plan = plan.dense_slots
let payload_slots plan = plan.payload_slots
let observation_ids plan=Hashtbl.to_seq_keys plan.observations |>List.of_seq

exception Unsupported_shape
let require condition = if not condition then raise Unsupported_shape
let element name node =
  match Xml.elements node with [child] when Xml.tag child=name -> child | _ -> raise Unsupported_shape
let children_are names node = List.for_all (fun child -> List.mem (Xml.tag child) names) (Xml.elements node)
let id = Xml.attr "id"
let known table key = match Hashtbl.find_opt table key with Some value->value | None->raise Unsupported_shape
let index ids =
  let table=Hashtbl.create (List.length ids) in
  List.iteri(fun i key->require (key<>"" && not(Hashtbl.mem table key));Hashtbl.add table key i)ids;
  table
let positive node =
  ignore(element "positive" node);
  match int_of_string_opt (Xml.attr "value" node) with
  | Some n when n>0->n | _->raise Unsupported_shape
let multiset node =
  match Xml.elements (element "numberof" (Xml.one "structure" node)) with
  | [weight; value] when Xml.tag weight="subterm" && Xml.tag value="subterm" ->
    positive (element "numberconstant" weight),value
  | _ -> raise Unsupported_shape

let certify ~check anchor places events =
  let projected=Array.map(fun (place:place)->
      let coordinates=Array.to_list place.sorts |> List.mapi(fun i sort->i,sort)
        |> List.filter_map(fun(i,sort)->if sort=anchor then Some i else None) in
      match coordinates with []-> -1 | [i]->i | _->raise Unsupported_shape)places in
  let tuples=Array.mapi(fun i p->if projected.(i)>=0 && Array.length p.sorts>1 then projected.(i) else -1)places in
  require(Array.exists (fun coordinate->coordinate>=0) tuples);
  let projection=Array.map(fun (event:event)->
      check();
      let variable=ref None in
      let arcs list=List.filter_map(fun arc->
          let i=projected.(arc.place) in
          if i<0 then None else
          match arc.pattern.(i) with
          | Constant _->raise Unsupported_shape
          | Variable v->
            require(Option.is_none !variable || !variable=Some v);
            variable:=Some v;
            Some(arc.place,arc.weight))list in
      (* For any fixed anchor color, a firing either has no effect or fires
         these arcs as a unit. Dropping guards and the other coordinates can
         only add paths. Check the whole resulting graph for capacity one. *)
      Petri.Arcs.normalize(List.map(fun(i,n)->i,Z.of_int n)(arcs event.inputs)),
      Petri.Arcs.normalize(List.map(fun(i,n)->i,Z.of_int n)(arcs event.outputs)))events in
  let initial=Array.mapi(fun i (p:place)->if projected.(i)>=0 then Z.of_int p.initial else Z.zero)places in
  let pending=Queue.create() and seen=Hashtbl.create 128 in
  let push state =
    if not(Hashtbl.mem seen state) then begin
      require(Hashtbl.length seen<5000);
      Array.iteri(fun i value->if tuples.(i)>=0 then require(Z.leq value Z.one))state;
      Hashtbl.add seen state ();
      Queue.push state pending
    end in
  push initial;
  while not(Queue.is_empty pending) do
    check();
    let current=Queue.pop pending in
    Array.iter(fun(pre,post)->
        if List.for_all(fun(i,w)->Z.geq current.(i) w)pre then begin
          let next=Array.copy current in
          List.iter(fun(i,w)->next.(i)<-Z.sub next.(i) w)pre;
          List.iter(fun(i,w)->next.(i)<-Z.add next.(i) w)post;
          push next
        end)projection
  done;
  tuples,Hashtbl.length seen

let compile ~check path =
  try
    let root=Xml.load path in
    require(Xml.tag root="pnml");
    let net=Xml.one "net" root in
    require(Xml.attr "type" net="http://www.pnml.org/version-2009/grammar/symmetricnet");
    require(children_are ["page";"name";"declaration";"toolspecific"] net);
    let page=Xml.one "page" net in
    require(children_are ["place";"transition";"arc";"name";"graphics";"toolspecific"] page);
    let declarations=element "declarations" (Xml.one "structure" (Xml.one "declaration" net)) in
    require(children_are ["namedsort";"variabledecl"] declarations);
    let sorts=Xml.named "namedsort" declarations in
    ignore(index (List.map id sorts));
    let atomic,product=List.partition (fun s->
        match Xml.elements s with [d]->List.mem (Xml.tag d) ["cyclicenumeration";"finiteenumeration"] | _->false)sorts in
    let sort_ids=index (List.map id atomic) in
    let constants=Hashtbl.create 128 in
    let sizes=Array.of_list(List.mapi(fun sort node->
        let domain=List.hd(Xml.elements node) in
        let values=Xml.elements domain in
        require(values<>[]);
        List.iteri(fun value constant->
            check();
            require(Xml.tag constant="feconstant" && Xml.elements constant=[]);
            let name=id constant in
            require(not(Hashtbl.mem constants name));
            Hashtbl.add constants name (sort,value))values;
        List.length values)atomic) in
    let color_names=Array.of_list(List.map(fun node->
      List.hd(Xml.elements node) |>Xml.elements |>List.map(fun node->
        match node with
        | Xml.E(_,_,attrs,_)->Option.value ~default:(id node) (List.assoc_opt ("","name") attrs)
        | _->raise Unsupported_shape)
      |>Array.of_list)atomic) in
    let components=Hashtbl.create (List.length sorts) in
    Hashtbl.iter(fun name i->Hashtbl.add components name [|i|])sort_ids;
    List.iter(fun sort->
        let members=Xml.elements(element "productsort" sort) in
        require(List.length members>=2 && List.for_all(fun n->Xml.tag n="usersort" && Xml.elements n=[])members);
        Hashtbl.add components (id sort)
          (Array.of_list(List.map(fun n->known sort_ids (Xml.attr "declaration" n))members)))product;
    let variables=Xml.named "variabledecl" declarations in
    let var_ids=index(List.map id variables) in
    let variable_sorts=Array.of_list(List.map(fun v->
        known sort_ids (Xml.attr "declaration" (element "usersort" v)))variables) in
    let fixed_colors=Array.make (Array.length sizes) Int_set.empty in
    let literal node =
      require(Xml.elements node=[]);
      match Xml.tag node with
      | "variable"->
        let v=known var_ids (Xml.attr "refvariable" node) in Variable v,variable_sorts.(v)
      | "useroperator"->
        let sort,value=known constants (Xml.attr "declaration" node) in
        fixed_colors.(sort)<-Int_set.add value fixed_colors.(sort);
        Constant value,sort
      | _ -> raise Unsupported_shape in
    let place_nodes=Xml.named "place" page and transition_nodes=Xml.named "transition" page in
    let place_ids=index(List.map id place_nodes) and event_ids=index(List.map id transition_nodes) in
    Hashtbl.iter(fun name _->require(not(Hashtbl.mem event_ids name)))place_ids;
    let arc_nodes=Xml.named "arc" page in
    let arc_ids=index(List.map id arc_nodes) in
    Hashtbl.iter(fun name _->
        require(not(Hashtbl.mem place_ids name || Hashtbl.mem event_ids name)))arc_ids;
    let places=Array.of_list(List.map(fun node->
        check();
        require(children_are ["name";"type";"hlinitialMarking";"graphics";"toolspecific"] node);
        let name=Xml.attr "declaration" (element "usersort" (Xml.one "structure" (Xml.one "type" node))) in
        let sorts=known components name in
        let size=ref 1 in
        let strides=Array.map(fun s->
            let stride= !size in
            require(stride<max_int/sizes.(s));
            size:=stride*sizes.(s);
            stride)sorts in
        let initial=match Xml.optional "hlinitialMarking" node with
          | None->0
          | Some marking->
            require(Array.length sorts=1);
            let weight,value=multiset marking in
            require(Xml.attr "declaration" (element "usersort" (element "all" value))=name);
            weight in
        {id=id node;sorts;strides;size= !size;initial})place_nodes) in
    let arcs=Array.make (List.length transition_nodes) ([],[]) in
    List.iter(fun arc->
        check();
        require(children_are ["name";"hlinscription";"graphics";"toolspecific"] arc);
        let source=Xml.attr "source" arc and target=Xml.attr "target" arc in
        let place,event,input=match Hashtbl.find_opt place_ids source with
          | Some p->p,known event_ids target,true
          | None->known place_ids target,known event_ids source,false in
        let sorts=places.(place).sorts in
        let weight,value=multiset (Xml.one "hlinscription" arc) in
        let terms=if Array.length sorts=1 then [value] else Xml.elements(element "tuple" value) in
        require(List.length terms=Array.length sorts);
        let pattern=Array.of_list(List.mapi(fun i term->
            match Xml.elements term with
            | [node] when Xml.tag term="subterm"->
              let operand,sort=literal node in require(sort=sorts.(i));operand
            | _->raise Unsupported_shape)terms) in
        let entry={place;pattern;weight} and pre,post=arcs.(event) in
        arcs.(event)<-(if input then entry::pre,post else pre,entry::post))
      arc_nodes;
    let events=Array.of_list(List.mapi(fun i t->
        check();
        require(children_are ["name";"condition";"graphics";"toolspecific"] t);
        let used=ref Int_map.empty in
        let use=function Variable v->used:=Int_map.add v () !used | Constant _->() in
        let inputs,outputs=arcs.(i) in
        List.iter(fun a->Array.iter use a.pattern)(inputs @ outputs);
        let guard=Option.map(fun c->
            match Xml.elements(Xml.one "structure" c) with
            | [g] when List.mem (Xml.tag g) ["equality";"inequality"]->
              (match Xml.elements g with
               | [a;b] when Xml.tag a="subterm" && Xml.tag b="subterm"->
                 let term n=match Xml.elements n with [x]->literal x | _->raise Unsupported_shape in
                 let left,l=term a and right,r=term b in
                 require(l=r);use left;use right;
                 {equal=Xml.tag g="equality";left;right}
               | _->raise Unsupported_shape)
            | _->raise Unsupported_shape)(Xml.optional "condition" t) in
        let inputs=List.stable_sort(fun a b->Int.compare places.(a.place).initial places.(b.place).initial)
            (List.rev inputs) in
        {id=id t;inputs;outputs=List.rev outputs;guard;variables=List.map fst(Int_map.bindings !used)})transition_nodes) in
    Array.fold_left(fun best (anchor,n)->
        try
          let coordinates,projection_states=certify ~check anchor places events in
          let dense_slots,payload_slots=Array.fold_left(fun (dense,sparse) (i,p)->
              if coordinates.(i)<0 then dense,sparse else
              Z.add dense (Z.of_int p.size),Z.add sparse (Z.of_int n))
              (Z.zero,Z.zero)(Array.mapi(fun i p->i,p)places) in
          let gain=Z.sub dense_slots payload_slots in
          let worthwhile=Z.sign gain>0 &&
            Option.fold ~none:true ~some:(fun p->Z.gt gain (Z.sub p.dense_slots p.payload_slots))best in
          if worthwhile then Some {places;events;sizes;variable_sorts;color_names;anchor;coordinates;projection_states;
            dense_slots;payload_slots;fixed_colors;observations=Hashtbl.create 0}
          else best
        with Unsupported_shape->best)None(Array.mapi(fun i n->i,n)sizes)
  with Unsupported_shape | Status.Error((Status.Invalid_input | Status.Unsupported),_)->None

(* Propose P/T place families by expanding each non-fixed value of a colored
   sort. The regular unfolding names its places as <colored-place>_<tuple>;
   require a complete, unambiguous match before returning any candidate. *)
let population_candidates ~check (net:Petri.t) path =
  match compile ~check path with
  | None -> []
  | Some plan ->
    let pt=Hashtbl.create (Array.length net.places) in
    Array.iteri(fun i (place:Petri.place)->Hashtbl.replace pt place.id i)net.places;
    let candidates=ref [] in
    Array.iteri(fun sort size->
      check();
      let values=List.init size Fun.id |> List.filter(fun n->not(Int_set.mem n plan.fixed_colors.(sort))) in
      if List.length values>1 then begin
        let roles value =
          let found=Hashtbl.create 32 and valid=ref true in
          Array.iter(fun (place:place)->
            let fields=Array.to_list(Array.mapi(fun i s->i,s)place.sorts)
              |> List.filter(fun(_,s)->s=sort) in
            match fields with
            | []->()
            | [_]->
              let other_count=place.size / plan.sizes.(sort) in
              for other=0 to other_count-1 do
                check();
                let rem=ref other in
                let tuple=Array.to_list(Array.map(fun s->
                  if s=sort then string_of_int value else begin
                    let coordinate= !rem mod plan.sizes.(s) in
                    rem:= !rem / plan.sizes.(s);
                    string_of_int coordinate
                  end)place.sorts) in
                let id=place.id^"_"^String.concat "_" tuple in
                match Hashtbl.find_opt pt id with
                | None->valid:=false
                | Some p->Hashtbl.replace found (place.id,other) p
              done
            | _->valid:=false
          )plan.places;
          if !valid then Some found else None in
        match List.map(fun value->value,roles value)values with
        | []->()
        | (_,None)::_->()
        | (_,Some first)::rest when List.for_all(fun(_,r)->Option.fold ~none:false ~some:(fun x->
            Hashtbl.length x=Hashtbl.length first && Hashtbl.fold(fun key _ ok->ok && Hashtbl.mem x key)first true)r)rest ->
          let keys=Hashtbl.fold(fun key _ acc->key::acc)first [] |> List.sort compare in
          let members=Array.of_list(List.map(fun(_,roles)->
            let roles=Option.get roles in
            Array.of_list(List.map(fun key->Hashtbl.find roles key)keys))((List.hd values,Some first)::rest)) in
          if Array.for_all(fun member->Array.length member=Array.length members.(0))members then
            candidates:=members::!candidates
        | _->()
      end
    )plan.sizes;
    List.rev !candidates

type marking = { cells:int Int_map.t Int_map.t; hash:int }
let initial = {cells=Int_map.empty;hash=0}
let cell m place = Option.value ~default:Int_map.empty (Int_map.find_opt place m.cells)
let coordinate plan place key =
  let field=plan.coordinates.(place) in
  key / plan.places.(place).strides.(field) mod plan.sizes.(plan.anchor)
let get plan m place key =
  let data=cell m place in
  if plan.coordinates.(place)>=0 then
    if Int_map.find_opt (coordinate plan place key) data=Some(key+1) then 1 else 0
  else Option.value ~default:plan.places.(place).initial (Int_map.find_opt key data)

let observation_enabled plan marking id =
  Option.map(List.for_all(fun (p,rank,need)->Z.geq (Z.of_int(get plan marking p rank)) need))
    (Hashtbl.find_opt plan.observations id)

let grounded_rank plan env arc =
  Array.fold_left(fun (i,rank) operand->
    let value=match operand with Constant n->n | Variable v->env.(v) in
    i+1,rank+value*plan.places.(arc.place).strides.(i)
  )(0,0)arc.pattern |>snd

type unfolding = { bindings:(string, ground_binding) Hashtbl.t; cardinalities:int array }

module Incidence = Hashtbl.Make(struct
  type t = Petri.Arcs.arcs * Petri.Arcs.arcs
  let equal = (=)
  let hash (pre,post) =
    let mix h (place,weight) = ((h * 65599 + place) * 65599) lxor Z.hash weight in
    List.fold_left mix (List.fold_left mix 0 pre * 65599 + 1) post
end)

(* The spelling of places only proposes a mapping. Unmapped colors must stay
   empty, and all ground firings on the remaining places must match exactly. *)
let verify_unfolding ~check plan (net:Petri.t) =
  let exception Different of string in
  let mismatch message=raise(Different message) in
  try
    let pt=Hashtbl.create (Array.length net.places) in
    Array.iteri(fun i (p:Petri.place)->check();Hashtbl.add pt p.id (i,p.initial))net.places;
    let seen=Array.make (Array.length net.places) false in
    let mapped=Array.map(fun (place:place)->
      Array.init place.size (fun rank->
        check();
        let suffix=Array.to_list(Array.mapi(fun field sort->
          plan.color_names.(sort).(rank / place.strides.(field) mod plan.sizes.(sort)))place.sorts) in
        let name=place.id^"_"^String.concat "_" suffix in
        match Hashtbl.find_opt pt name with
        | Some(i,n) when not seen.(i) && Z.equal n (Z.of_int place.initial)->seen.(i)<-true;i
        | None when place.initial=0-> -1
        | _->mismatch ("unmatched unfolded place "^name))
    )plan.places in
    if not(Array.for_all Fun.id seen) then mismatch "extra places in the unfolded model";
    let arcs=Incidence.create (Array.length net.transitions) in
    Array.iter(fun (event:Petri.transition)->
      check();
      let pair=event.pre,event.post in
      let peers=Option.value ~default:[] (Incidence.find_opt arcs pair) in
      Incidence.replace arcs pair (event.id::peers))net.transitions;
    let env=Array.make (Array.length plan.variable_sorts) (-1) in
    let value=function Constant n->n | Variable v->env.(v) in
    let grounded arcs=List.map(fun arc->
      mapped.(arc.place).(grounded_rank plan env arc),Z.of_int arc.weight)arcs |>Petri.Arcs.normalize in
    let bindings=Hashtbl.create (Array.length net.transitions) in
    let cardinalities=Array.make (Array.length plan.events) 0 in
    Array.iteri(fun template event->
      let guard ()=match event.guard with
        | None->true
        | Some g->let a=value g.left and b=value g.right in a<0 || b<0 || (a=b)=g.equal in
      let rec enumerate code = function
        | []->
          if guard () then begin
            let pre=grounded event.inputs in
            let unmapped=function (p,_) when p<0->true | _->false in
            (* Every omitted place starts empty. A transition that can supply
               the first token there would have no omitted place in its pre. *)
            if not(List.exists unmapped pre) then begin
              let post=grounded event.outputs in
              if List.exists unmapped post then mismatch ("binding produces into an omitted place: "^event.id);
              let pair=pre,post in
              match Incidence.find_opt arcs pair with
              | Some(id::rest)->
                if rest=[] then Incidence.remove arcs pair else Incidence.replace arcs pair rest;
                cardinalities.(template)<-cardinalities.(template)+1;
                Hashtbl.add bindings id {template;code}
              | _->mismatch ("unmatched binding of "^event.id)
            end
          end
        | v::rest->
          let size=plan.sizes.(plan.variable_sorts.(v)) in
          if code>max_int/size-1 then mismatch "binding identifier exceeds integer capacity";
          for n=0 to size-1 do
            check();env.(v)<-n;
            if guard () then enumerate (code*size+n) rest
          done;
          env.(v)<- -1 in
      enumerate 0 event.variables)plan.events;
    if Incidence.length arcs<>0 then mismatch "extra transitions in the unfolded model";
    Ok {bindings;cardinalities}
  with Different message->Error message

let lookup_binding unfolding id=Hashtbl.find_opt unfolding.bindings id
let binding_template b=b.template
let binding_count unfolding template=unfolding.cardinalities.(template)

let binding_values plan binding =
  let event=plan.events.(binding.template) in
  let _,values=List.fold_left(fun (code,values) v->
    let size=plan.sizes.(plan.variable_sorts.(v)) in
    code/size,(v,code mod size)::values)(binding.code,[]) (List.rev event.variables) in
  values

let binding_colors plan binding =
  List.filter_map(fun (v,value)->
    let sort=plan.variable_sorts.(v) in
    if Int_set.mem value plan.fixed_colors.(sort) then None else Some(sort,value)
  )(binding_values plan binding)

let with_binding_observations plan observations =
  let fixed_colors=Array.copy plan.fixed_colors in
  let predicates=Hashtbl.create (List.length observations) in
  List.iter(fun (name,binding)->
    let event=plan.events.(binding.template) in
    let env=Array.make (Array.length plan.variable_sorts) (-1) in
    List.iter(fun (v,n)->
      let sort=plan.variable_sorts.(v) in
      env.(v)<-n;
      fixed_colors.(sort)<-Int_set.add n fixed_colors.(sort)
    )(binding_values plan binding);
    let arcs=List.map(fun arc->(arc.place,grounded_rank plan env arc),Z.of_int arc.weight)event.inputs in
    let merged=List.fold_left(fun map (key,w)->
      let n=Option.value ~default:Z.zero (List.assoc_opt key map) in
      (key,Z.add n w)::List.remove_assoc key map)[]arcs in
    let obs=List.map(fun ((p,rank),weight)->p,rank,weight)merged in
    Hashtbl.add predicates name obs)observations;
  {plan with fixed_colors;observations=predicates}

let update plan m place key delta =
  let data=cell m place in
  let slot,default,next=
    if plan.coordinates.(place)>=0 then
      let slot=coordinate plan place key in
      if delta<0 then slot,0,0
      else begin
        if delta<>1 || Int_map.mem slot data then
          Status.fail Internal_error "certified colored slot exceeded";
        slot,0,key+1
      end
    else
      let default=plan.places.(place).initial in
      let old=Option.value ~default (Int_map.find_opt key data) in
      if delta>0 && old>max_int-delta then Status.fail Unsupported "colored token counter overflow";
      key,default,old+delta in
  let hash=match Int_map.find_opt slot data with
    | None->m.hash | Some value->m.hash lxor Hashtbl.hash (place,slot,value) in
  let data,hash=if next=default then Int_map.remove slot data,hash
    else Int_map.add slot next data,hash lxor Hashtbl.hash(place,slot,next) in
  let cells=if Int_map.is_empty data then Int_map.remove place m.cells
    else Int_map.add place data m.cells in
  {cells;hash}

let token_total plan m p =
  let data=cell m p in
  if plan.coordinates.(p)>=0 then Z.of_int (Int_map.cardinal data)
  else
    let place=plan.places.(p) in
    Int_map.fold(fun _ n count->Z.add count (Z.of_int(n-place.initial)))data
      (Z.mul(Z.of_int place.size)(Z.of_int place.initial))

module States = Hashtbl.Make(struct
    type t=marking
    let hash m=m.hash
    let equal a b=Int_map.equal (Int_map.equal Int.equal) a.cells b.cells
  end)

let iter_deviations plan marking visit =
  Int_map.iter(fun p entries->
      if plan.coordinates.(p)>=0 then Int_map.iter(fun _ rank->visit p (rank-1) 1)entries
      else Int_map.iter(fun rank value->visit p rank (value-plan.places.(p).initial))entries)
    marking.cells

let color plan place field rank =
  rank / place.strides.(field) mod plan.sizes.(place.sorts.(field))

module Symmetry = struct
  type t = { interchangeable:bool array; normalization:(int * int array) list }
  type bindings = { symmetry:t; active:Int_set.t array; anchor_classes:int list Int_map.t }

  let create plan =
    let used=Array.make (Array.length plan.sizes) false in
    Array.iter(fun event->List.iter(fun v->used.(plan.variable_sorts.(v))<-true)event.variables)
      plan.events;
    let interchangeable=Array.mapi(fun sort size->
        used.(sort) && size-Int_set.cardinal plan.fixed_colors.(sort)>1)plan.sizes in
    let coordinates sort =
      let fields=Array.map(fun p->
          let field=ref (-1) in
          Array.iteri(fun i s->if sort=s then field:=(if !field= -1 then i else -2))p.sorts;
          !field)plan.places in
      if Array.exists ((=)(-2)) fields then None else Some(sort,fields) in
    let candidates=Array.to_list(Array.mapi(fun sort enabled->sort,enabled)interchangeable)
        |> List.filter_map(fun(sort,enabled)->if enabled then Some sort else None) in
    let normalization=List.filter_map coordinates
        (List.filter ((<>)plan.anchor) candidates @ List.filter ((=)plan.anchor) candidates) in
    if candidates=[] then None else Some {interchangeable;normalization}

  let active plan symmetry marking =
    let active=Array.copy plan.fixed_colors in
    iter_deviations plan marking (fun p rank _->
        let place=plan.places.(p) in
        Array.iteri(fun field sort->
            if symmetry.interchangeable.(sort) then
              active.(sort)<-Int_set.add (color plan place field rank) active.(sort))place.sorts);
    active

  let add_occurrence plan fields fixed signatures p rank delta =
    let field=fields.(p) in
    if field<0 then signatures else
      let place=plan.places.(p) in
      let n=color plan place field rank in
      if Int_set.mem n fixed then signatures else
        let entry=p,rank-n*place.strides.(field),delta in
        Int_map.update n
          (fun entries->Some(entry::Option.value ~default:[] entries))signatures

  (* Equal signatures certify a transposition that fixes the source marking
     and every other sort. Literal colors are excluded from these classes. *)
  let anchor_classes plan symmetry marking =
    match List.assoc_opt plan.anchor symmetry.normalization with
    | None->Int_map.empty
    | Some fields->
      let add=add_occurrence plan fields plan.fixed_colors.(plan.anchor) in
      let signatures=ref Int_map.empty in
      iter_deviations plan marking (fun p rank delta->
          signatures:=add !signatures p rank delta);
      let groups=Hashtbl.create (Int_map.cardinal !signatures) in
      Int_map.iter(fun n entries->
          let signature=List.sort compare entries in
          let members=Option.value ~default:[] (Hashtbl.find_opt groups signature) in
          Hashtbl.replace groups signature (n::members))!signatures;
      Hashtbl.fold(fun _ members classes->
          match members with
          | [] | [_]->classes
          | _->
            let ascending=List.rev members in
            List.fold_left(fun acc n->Int_map.add n ascending acc)classes ascending)
        groups Int_map.empty

  let bindings plan symmetry marking =
    {symmetry;active=active plan symmetry marking;
     anchor_classes=anchor_classes plan symmetry marking}

  let anchor_class_bindings bindings = Int_map.bindings bindings.anchor_classes

  (* Holding all other sorts fixed, a color's signature is its complete
     multiset of occurrences. Repeated passes let a rename in one sort expose
     equal signatures in another. Every relabeling is still an automorphism. *)
  let normalize ~check plan symmetry marking =
    let pass marking =
      let rows=ref [] in
      iter_deviations plan marking (fun p rank delta->rows:=(p,rank,delta)::!rows);
      let changed=ref false in
      List.iter(fun (sort,fields)->
          check();
          let fixed=plan.fixed_colors.(sort) in
          let add=add_occurrence plan fields fixed in
          let signatures=List.fold_left(fun signatures (p,rank,delta)->add signatures p rank delta)
              Int_map.empty !rows in
          let ordered=Int_map.bindings signatures
              |> List.map(fun (n,entries)->List.sort compare entries,n)
              |> List.sort compare in
          let rec assign next renaming = function
            | []->renaming
            | remaining when Int_set.mem next fixed->assign (next+1) renaming remaining
            | (_,n)::rest->
              let renaming=if n=next then renaming else Int_map.add n next renaming in
              assign (next+1) renaming rest in
          let renaming=assign 0 Int_map.empty ordered in
          if not(Int_map.is_empty renaming) then begin
            changed:=true;
            rows:=List.map(fun ((p,rank,delta) as row)->
                let field=fields.(p) in
                if field<0 then row else
                  let place=plan.places.(p) in
                  let n=color plan place field rank in
                  match Int_map.find_opt n renaming with
                  | None->row
                  | Some k->p,rank+(k-n)*place.strides.(field),delta)!rows
          end)symmetry.normalization;
      if !changed then List.fold_left(fun m (p,rank,delta)->update plan m p rank delta) initial !rows
      else marking in
    let seen=States.create (List.length symmetry.normalization+1) in
    let equal a b=Int_map.equal (Int_map.equal Int.equal) a.cells b.cells in
    let rec refine remaining marking =
      check();
      if remaining=0 then marking else
      let next=pass marking in
      if equal next marking || States.mem seen next then marking
      else begin
        States.add seen next ();
        refine (remaining-1) next
      end in
    States.add seen marking ();
    refine (max 1 (List.length symmetry.normalization)) marking
end

let each_successor ~check ?symmetry plan event initial emit =
  let env=Array.make(Array.length plan.variable_sorts)(-1) in
  let representative v n =
    match symmetry with
    | Some (bindings:Symmetry.bindings) when plan.variable_sorts.(v)=plan.anchor->
      (match Int_map.find_opt n bindings.anchor_classes with
       | None->true
       | Some members->
         (* Only permutations fixing the partial binding are permitted. Each
            bound color remains available, with one choice among the others. *)
         let bound color=List.exists(fun w->
             plan.variable_sorts.(w)=plan.anchor && env.(w)=color)event.variables in
         bound n || List.find_opt (fun color->not(bound color)) members=Some n)
    | _->true in
  let each_color sort f =
    match symmetry with
    | Some bindings when bindings.symmetry.interchangeable.(sort)->
      let bound=List.fold_left(fun colors v->
          if env.(v)>=0 && plan.variable_sorts.(v)=sort then Int_set.add env.(v) colors else colors)
          bindings.active.(sort) event.variables in
      (* Permutations fixing the source and the partial binding act transitively
         on the remaining colors. Keep one fresh choice and all equalities. *)
      Int_set.iter f bound;
      let rec fresh n =
        if n<plan.sizes.(sort) then
          if Int_set.mem n bound then fresh (n+1) else f n in
      fresh 0
    | _->for n=0 to plan.sizes.(sort)-1 do f n done in
  let value=function Constant n->n | Variable v->env.(v) in
  let guard ()=match event.guard with
    | None->true
    | Some g->let a=value g.left and b=value g.right in a<0 || b<0 || (a=b)=g.equal in
  let key place pattern =
    let rank=ref 0 in
    Array.iteri(fun i term->rank:= !rank+value term*plan.places.(place).strides.(i))pattern;
    !rank in
  let rec unbound state = function
    | []->
      if guard () then
        emit(List.fold_left(fun m arc->update plan m arc.place (key arc.place arc.pattern) arc.weight)
               state event.outputs)
    | v::rest->
      if env.(v)>=0 then unbound state rest else begin
        each_color plan.variable_sorts.(v) (fun n->
          check();
          if representative v n then begin
            env.(v)<-n;
            if guard () then unbound state rest;
            env.(v)<- -1
          end)
      end in
  let rec inputs state = function
    | []->unbound state event.variables
    | arc::rest->
      let p=arc.place and pattern=arc.pattern in
      let place=plan.places.(p) in
      let consume rank =
        check();
        if get plan state p rank>=arc.weight then begin
          let rec bind i =
            if i=Array.length pattern then begin
              if guard () then inputs (update plan state p rank (-arc.weight)) rest
            end else
              let n=rank/place.strides.(i) mod plan.sizes.(place.sorts.(i)) in
              match pattern.(i) with
              | Variable v when env.(v)<0 && representative v n->
                env.(v)<-n;bind(i+1);env.(v)<- -1
              | term when value term=n->bind(i+1)
              | _->() in
          bind 0
        end in
      if Array.for_all(fun v->value v>=0)pattern then consume (key p pattern)
      else
        let data=cell state p and field=plan.coordinates.(p) in
        if field>=0 then begin
          let anchor=value pattern.(field) in
          if anchor>=0 then Option.iter(fun rank->consume(rank-1))(Int_map.find_opt anchor data)
          else Int_map.iter(fun _ rank->consume(rank-1))data
        end else if place.initial=0 then Int_map.iter(fun rank _->consume rank)data
        (* Uniform initial markings are supported only on scalar places. *)
        else each_color place.sorts.(0) consume in
  inputs initial event.inputs

type graph={ markings:marking array; edge_offsets:int array; edge_events:int array;
             edge_targets:int array; rounds:int; complete:bool; expanded_count:int }
type traversal={ stored:int; deadlocks:int; rounds:int; complete:bool }

let each_marking_successor ~check ?symmetry plan marking emit =
  let bindings=Option.map(fun s->Symmetry.bindings plan s marking)symmetry in
  Array.iteri(fun event transition->
      each_successor ~check ?symmetry:bindings plan transition marking (fun next->
          let next=match symmetry with
            | None->next
            | Some s->Symmetry.normalize ~check plan s next in
          emit event next))plan.events

let traverse ~check ~memory ?symmetry ?on_edges ?(on_discover=fun _->())
    ?on_expansion ?(on_checkpoint=(fun _ _->false)) ~on_marking ~on_round plan =
  let visited=States.create 128 and queue=Queue.create() in
  let exception Finished in
  let live_word_limit=memory / (Sys.word_size/8) / 4 * 3 in
  let push marking=match States.find_opt visited marking with
    | Some id->id
    | None->
      let id=States.length visited in
      if id land 1023=0 && (Gc.quick_stat()).heap_words > live_word_limit then begin
        Gc.full_major();
        if (Gc.stat()).live_words > live_word_limit then raise Out_of_memory
      end;
      States.add visited marking id;
      if on_marking id marking then raise Finished;
      Queue.push (id,marking) queue;
      if id land 8191=0 then on_discover (id+1);
      id in
  let rounds=ref 0 and deadlocks=ref 0 in
  let complete=try
      ignore(push initial);
      while not(Queue.is_empty queue) do
        incr rounds;
        on_round !rounds (States.length visited);
        for _=1 to Queue.length queue do
          check();
          let id,current=Queue.pop queue in
          let row=if Option.is_some on_edges || Option.is_some on_expansion
            then Some(Hashtbl.create 12) else None in
          let enabled=ref false in
          each_marking_successor ~check ?symmetry plan current (fun event next->
              enabled:=true;
              let target=push next in
              Option.iter(fun row->Hashtbl.replace row (event,target) ())row);
          if not !enabled then incr deadlocks;
          Option.iter(fun row->
            let edges=Hashtbl.to_seq_keys row |> List.of_seq in
            Option.iter(fun record->record id edges)on_edges;
            if Option.fold ~none:false ~some:(fun observe->observe id current edges)on_expansion
            then raise Finished)row
        done;
        if on_checkpoint !rounds (States.length visited) then raise Finished
      done;
      true
    with Finished->false in
  {stored=States.length visited;deadlocks= !deadlocks;rounds= !rounds;complete}

let explore ~check ~memory ?symmetry ?on_discover ?on_expansion
    ?checkpoint_limit ?on_checkpoint ~on_round plan =
  let markings=Dynarray.create() and edge_offsets=Dynarray.create()
  and edge_events=Dynarray.create() and edge_targets=Dynarray.create() in
  (* Discovery and expansion assign consecutive IDs in queue order. *)
  Dynarray.add_last edge_offsets 0;
  let on_marking _ marking=Dynarray.add_last markings marking;false in
  let on_edges _ row=
    List.iter(fun(event,target)->Dynarray.add_last edge_events event;
      Dynarray.add_last edge_targets target)row;
    Dynarray.add_last edge_offsets (Dynarray.length edge_targets) in
  let snapshot count rounds complete =
    let expanded_count=min count (Dynarray.length edge_offsets-1) in
    let last=Dynarray.get edge_offsets expanded_count in
    {markings=Array.init count (Dynarray.get markings);
     edge_offsets=Array.init (count+1) (fun i->Dynarray.get edge_offsets (min i expanded_count));
     edge_events=Array.init last (Dynarray.get edge_events);
     edge_targets=Array.init last (Dynarray.get edge_targets);rounds;complete;expanded_count} in
  let last_expanded=ref (-1) in
  let checkpoint round stored =
    match on_checkpoint with
    | None->false
    | Some callback->
      let count=Option.fold ~none:stored ~some:(min stored)checkpoint_limit in
      let expanded=min count (Dynarray.length edge_offsets-1) in
      if round mod 8<>0 || (checkpoint_limit=None && stored>250_000) || expanded= !last_expanded then false
      else begin
        last_expanded:=expanded;
        callback(snapshot count round false)
      end in
  let traversal=traverse ~check ~memory ?symmetry ?on_discover ?on_expansion ~on_marking ~on_edges ~on_round
      ~on_checkpoint:checkpoint plan in
  if traversal.complete then
    {markings=Dynarray.to_array markings;edge_offsets=Dynarray.to_array edge_offsets;
     edge_events=Dynarray.to_array edge_events;edge_targets=Dynarray.to_array edge_targets;
     rounds=traversal.rounds;complete=true;expanded_count=traversal.stored}
  else snapshot traversal.stored traversal.rounds false

let iter_edges graph state f =
  for edge=graph.edge_offsets.(state) to graph.edge_offsets.(state+1)-1 do
    f graph.edge_events.(edge) graph.edge_targets.(edge)
  done

let edge_count graph = Array.length graph.edge_targets
