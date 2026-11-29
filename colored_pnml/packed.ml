open Model

type coordinate = { field:int option; key:sort; stride:int; values:int }
type member = { place:int; coordinate:coordinate; offset:int }
type bucket = { count:int; start:int }
type group = {
  key:sort;
  members:member array;
  buckets:bucket Int_map.t;
  width:int;
  bits:int;
  dense_colors:Z.t;
}
type layout = {
  groups:group list;
  residual:int array;
  bits:int;
  dense_colors:Z.t;
}
type state = { fields:string; residual_bags:tokens array; hash:int }

let coordinates sort =
  let usable key = match key.domain with Enumeration _ | Range _->key.size>1 | _->false in
  match sort.domain with
  | Product fields->
    let stride=ref sort.size in
    Array.to_list (Array.mapi(fun i key->
        stride:= !stride/key.size;
        if usable key then Some {field=Some i;key;stride= !stride;values=sort.size/key.size}
        else None)fields)
    |> List.filter_map Fun.id
  | _ when usable sort->[{field=None;key=sort;stride=1;values=1}]
  | _->[]

let split (coordinate:coordinate) rank =
  let block,low=rank/coordinate.stride,rank mod coordinate.stride in
  block mod coordinate.key.size,block/coordinate.key.size*coordinate.stride+low

let join (coordinate:coordinate) key value =
  (value/coordinate.stride*coordinate.key.size+key)*coordinate.stride+value mod coordinate.stride

let projected_terms coordinate inscription emit =
  let rec terms = function
    | Add parts->List.iter terms parts
    | Number(weight,term) when Z.sign weight>0->
      let key=match coordinate.field,term.value with
        | None,_->term
        | Some field,Tuple fields->fields.(field)
        | Some _,_->raise Exit in
      if not(singleton key) then raise Exit;
      emit key (Z.mul weight (cardinality term))
    | Number _->()
    | Subtract _->raise Exit in
  terms inscription

module Expressions = Map.Make(struct type t=expression let compare=compare end)

let equations ~check model coordinates =
  let rejected=Array.make (Array.length coordinates) false in
  let rows=ref [] in
  Array.iter(fun event->
      check();
      let apply sign terms (arc:arc) =
        match coordinates.(arc.place) with
        | None->terms
        | Some coordinate->
          let next=ref terms in
          (try projected_terms coordinate arc.inscription (fun key count->
               let count=if sign then count else Z.neg count in
               next:=Expressions.update key (fun row->
                   let row=Option.value ~default:Int_map.empty row in
                   Some (Int_map.update arc.place (fun n->
                       let n=Z.add count (Option.value ~default:Z.zero n) in
                       if Z.equal n Z.zero then None else Some n)row)) !next)
           with Exit->rejected.(arc.place)<-true);
          !next in
      let terms=List.fold_left (apply false) Expressions.empty event.inputs in
      let terms=List.fold_left (apply true) terms event.outputs in
      Expressions.iter(fun _ row->if not(Int_map.is_empty row) then rows:=row::!rows)terms)
    model.events;
  rejected,!rows

let conserved_components ~check model coordinates =
  let rejected,rows=equations ~check model coordinates in
  let active=Array.mapi(fun place coordinate->Option.is_some coordinate && not rejected.(place))coordinates in
  let root=Array.init (Array.length coordinates) Fun.id in
  let rec find i =
    if root.(i)=i then i else
      let r=find root.(i) in root.(i)<-r;r in
  let normalize row =
    Int_map.fold(fun place n normalized->
        let r=find place in
        if not active.(r) then normalized else
        Int_map.update r (fun old->
            let n=Z.add n (Option.value ~default:Z.zero old) in
            if Z.equal n Z.zero then None else Some n)normalized)row Int_map.empty in
  (* Each row must have total coefficient zero. Two opposite coefficients
     force their binary inclusion flags to agree. Applying these equalities
     can expose another row that forces exclusion of an auxiliary place. *)
  let rec simplify () =
    let changed=ref false in
    List.iter(fun row->
        check();
        let row=normalize row in
        match Int_map.bindings row with
        | [a,x;b,y] when Z.equal x (Z.neg y)->
          root.(a)<-b;
          changed:=true
        | []->()
        | (_,first)::rest when List.for_all(fun (_,n)->Z.sign n=Z.sign first)rest->
          Int_map.iter(fun place _->active.(place)<-false)row;
          changed:=true
        | _->())rows;
    if !changed then simplify () in
  simplify ();
  let rows=List.filter_map(fun row->
      let row=normalize row in
      if Int_map.is_empty row then None else Some row)rows in
  List.iter(fun row->
      let first=fst(Int_map.min_binding row) in
      Int_map.iter(fun place _->root.(find place)<-find first)row)rows;
  let invalid=Array.make (Array.length coordinates) false in
  List.iter(fun row->
      let first=fst(Int_map.min_binding row) in
      let sum=Int_map.fold(fun _ n acc->Z.add n acc)row Z.zero in
      if Z.sign sum<>0 then invalid.(find first)<-true)rows;
  Array.fold_left(fun groups place->
      let first=find place in
      if active.(first) && not invalid.(first) then
        Int_map.update first (fun members->Some (place::Option.value ~default:[] members))groups
      else groups)Int_map.empty (Array.init (Array.length coordinates) Fun.id)
  |> Int_map.bindings |> List.map (fun (_,members)->List.rev members)

let group ~check model key coordinates places =
  let offset=ref 0 in
  try
    let members=Array.of_list (List.map(fun place->
        let coordinate=Option.get coordinates.(place) in
        let member={place;coordinate;offset= !offset} in
        if coordinate.values>max_int - !offset then raise Exit;
        offset:= !offset+coordinate.values;
        member)places) in
    let initial=Array.fold_left(fun counts member->
        Int_map.fold(fun rank amount counts->
            check();
            let k,_=split member.coordinate rank in
            add_token k amount counts) model.places.(member.place).initial counts)Int_map.empty members in
    let width=Z.numbits(Z.of_int(!offset-1)) in
    let bits=ref 0 in
    let buckets=Int_map.mapi(fun _ count->
        if not (Z.fits_int count) || Z.gt count (Z.of_int ((max_int - !bits)/max 1 width)) then raise Exit;
        let count=Z.to_int count in
        let bucket={count;start= !bits} in
        bits:= !bits+count*width;
        bucket)initial in
    let dense_colors=Z.mul (Z.of_int !offset) (Z.of_int key.size) in
    Some {key;members;buckets;width;bits= !bits;dense_colors}
  with Exit->None

let detect ~check model =
  let per_place=Array.map(fun (p:place)->coordinates p.sort)model.places in
  let keys=Array.fold_left(fun acc coords->
      List.fold_left(fun acc (coord:coordinate)->
          if List.mem coord.key acc then acc else coord.key::acc)acc coords)[] per_place in
  let candidates=List.concat_map(fun key->
      (* Try first and last occurrence when the same sort has multiple roles
         in a tuple. Every accepted projection is independently certified. *)
      let for_order order =
        let coords=Array.map(fun fields->List.find_opt(fun (c:coordinate)->c.key=key)(order fields))per_place in
        conserved_components ~check model coords
        |> List.filter_map(fun places->
            match places with
            | [] | [_]->None
            | _->group ~check model key coords places) in
      for_order Fun.id @ for_order List.rev)keys in
  let beneficial (g:group) =
    g.bits>0 && Z.gt g.dense_colors (Z.of_int 256) &&
    Z.geq g.dense_colors (Z.mul (Z.of_int g.bits) (Z.of_int 4)) in
  let savings (g:group) = Z.sub g.dense_colors (Z.of_int g.bits) in
  let used=Array.make (Array.length model.places) false in
  let choose (groups,bits,dense_colors) (g:group) =
    if g.bits>max_int-bits || Array.exists(fun member->used.(member.place))g.members then
      groups,bits,dense_colors
    else begin
      Array.iter(fun member->used.(member.place)<-true)g.members;
      g::groups,bits+g.bits,Z.add dense_colors g.dense_colors
    end in
  let groups,bits,dense_colors=
    candidates |> List.filter beneficial
    |> List.sort(fun a b->Z.compare (savings b) (savings a))
    |> List.fold_left choose ([],0,Z.zero) in
  match groups with
  | []->None
  | _->
    let residual=Array.to_list(Array.mapi(fun p _->
        check();
        if used.(p) || constant_marking model p then None else Some p)model.places)
      |> List.filter_map Fun.id |> Array.of_list in
    Some {groups=List.rev groups;residual;bits;dense_colors}

let put bytes width start value =
  let rec store left bit value =
    if left>0 then begin
      let index=bit/8 and within=bit mod 8 in
      let n=min left (8-within) in
      let chunk=(value land ((1 lsl n)-1)) lsl within in
      Bytes.set bytes index (Char.chr(Char.code(Bytes.get bytes index) lor chunk));
      store (left-n) (bit+n) (value lsr n)
    end in
  store width start value

let get bytes width start =
  let rec read left bit acc shift =
    if left=0 then acc else
      let index=bit/8 and within=bit mod 8 in
      let n=min left (8-within) in
      let chunk=(Char.code bytes.[index] lsr within) land ((1 lsl n)-1) in
      read (left-n) (bit+n) (acc lor (chunk lsl shift)) (shift+n) in
  read width start 0 0

let pack (layout:layout) (marking:Simulation.marking) =
  let fields=Bytes.make (layout.bits/8 + if layout.bits mod 8=0 then 0 else 1) '\000' in
  let base=ref 0 in
  List.iter(fun (group:group)->
      let cursor=Hashtbl.create (Int_map.cardinal group.buckets) in
      (* Sorting by place and rank orders the codes within each bucket. *)
      Array.iter(fun member->
          Int_map.iter(fun rank amount->
              let key,value=split member.coordinate rank in
              let bucket=Int_map.find key group.buckets in
              let used=Option.value ~default:0 (Hashtbl.find_opt cursor key) in
              let count=Z.to_int amount in
              for slot=used to used+count-1 do
                put fields group.width (!base+bucket.start+slot*group.width) (member.offset+value)
              done;
              Hashtbl.replace cursor key (used+count)) marking.bags.(member.place))group.members;
      base:= !base+group.bits)layout.groups;
  {fields=Bytes.unsafe_to_string fields;
   residual_bags=Array.map(fun p->marking.bags.(p))layout.residual;hash=marking.hash}

let unpack model (layout:layout) state =
  let bags=Array.map(fun (p:place)->p.initial)model.places in
  Array.iteri(fun i p->bags.(p)<-state.residual_bags.(i))layout.residual;
  let base=ref 0 in
  List.iter(fun (group:group)->
      Array.iter(fun member->bags.(member.place)<-Int_map.empty)group.members;
      let rec locate code first last =
        if last-first=1 then group.members.(first) else
          let middle=(first+last)/2 in
          if code<group.members.(middle).offset then locate code first middle else locate code middle last in
      Int_map.iter(fun key bucket->
          for slot=0 to bucket.count-1 do
            let code=get state.fields group.width (!base+bucket.start+slot*group.width) in
            let member=locate code 0 (Array.length group.members) in
            let rank=join member.coordinate key (code-member.offset) in
            bags.(member.place)<-add_token rank Z.one bags.(member.place)
          done)group.buckets;
      base:= !base+group.bits)layout.groups;
  {Simulation.bags;hash=state.hash}

module States = Hashtbl.Make(struct
    type t=state
    let equal a b = String.equal a.fields b.fields && Array.for_all2 (Int_map.equal Z.equal) a.residual_bags b.residual_bags
    let hash state=state.hash
  end)

let state_space ~check ~memory ~progress model layout =
  let visited=States.create 128 in
  let add_new state =
    if States.mem visited state then false
    else (States.add visited state ();true) in
  Simulation.explore ~check ~memory ~progress ~pack:(pack layout) ~unpack:(unpack model layout) ~add_new model
