module Int_map = Map.Make(Int)

type marking = Petri.Arcs.arcs
type firing = { guard : marking; delta : marking }
type action = {
  shared : firing;
  local : firing list;
}
type block_class = { first : int; after : int }
type renaming = { shared_slots : int array; local_slots : int array array }
type resource_family = { columns : int array array array }
type plan = {
  widths : int array;
  initial : marking array;
  actions : action list array;
  classes : block_class array;
  renamings : renaming list;
  resources : resource_family list;
}

let prepare_frames ~check ?roles (net : Petri.t) blocks =
  let exception Invalid_partition in
  if Array.length blocks <> Array.length net.places then None else
  try
    (* Densify block IDs and order each local frame by its place IDs. For
       unfoldings, the repeated colored suffixes then line up across blocks. *)
    let ids = Hashtbl.create 32 in
    Hashtbl.add ids 0 0;
    let blocks = Array.map (fun old ->
      check ();
      if old < 0 then raise Invalid_partition;
      match Hashtbl.find_opt ids old with
      | Some block -> block
      | None -> let block = Hashtbl.length ids in Hashtbl.add ids old block; block
    ) blocks in
    let size = Hashtbl.length ids in
    if size < 3 then raise Invalid_partition;
    let members = Array.make size [] in
    Array.iteri (fun i block -> members.(block) <- i :: members.(block)) blocks;
    let widths = Array.map List.length members in
    let slots = Array.make (Array.length blocks) 0 in
    let initial = Array.map (fun places ->
      let key i=Option.fold ~none:0 ~some:(fun colors->colors.(i)) roles,net.places.(i).id in
      let ordered = List.sort (fun a b -> compare (key a) (key b)) places in
      List.filter_map Fun.id (List.mapi (fun local i ->
        slots.(i) <- local;
        let n = net.places.(i).initial in
        if Z.equal n Z.zero then None else Some (local, n)
      ) ordered)
    ) members in
    let groups = Array.init size (fun _ -> Hashtbl.create 16) in
    Array.iter (fun (tr : Petri.transition) ->
      check ();
      let resident = List.fold_left (fun current i ->
        let block = blocks.(i) in
        if block=0 || block=current then current
        else if current=0 then block
        else raise Invalid_partition
      ) 0 (Petri.Arcs.touched tr) in
      let split arcs =
        List.fold_left (fun (shared,local) (i,n) ->
          let arc = slots.(i), n in
          if blocks.(i)=0 then arc::shared,local else shared,arc::local
        ) ([],[]) arcs in
      let pg,pl = split tr.pre and dg,dl = split tr.delta in
      let firing guard delta = {guard=List.sort compare guard; delta=List.sort compare delta} in
      let shared = firing pg dg and local = firing pl dl in
      let group = groups.(resident) in
      let previous = Option.value ~default:[] (Hashtbl.find_opt group shared) in
      Hashtbl.replace group shared (local::previous)
    ) net.transitions;
    let actions = Array.map (fun table ->
      Hashtbl.fold (fun shared local acc ->
        {shared;local=List.sort_uniq compare local} :: acc
      ) table [] |> List.sort compare
    ) groups in
    (* Matching guards and effects in a common frame certify every
       permutation within a class. The interface stays fixed. Transition
       aliases have no effect on the state space or on deadlocks. *)
    let by_signature=Hashtbl.create size and class_order=ref [] in
    for block=1 to size-1 do
      check ();
      let key=widths.(block),initial.(block),actions.(block) in
      match Hashtbl.find_opt by_signature key with
      | Some members->members:=block::!members
      | None->
        let members=ref[block] in
        Hashtbl.add by_signature key members;
        class_order:=members::!class_order
    done;
    let next=ref 1 in
    let classes=List.rev_map (fun members->List.rev !members) !class_order in
    let ranges=List.map (fun members->
      let first= !next in
      next:=first+List.length members;
      {first;after= !next}
    ) classes |> Array.of_list in
    let order=Array.of_list (0::List.concat classes) in
    let reorder values=Array.map (Array.get values) order in
    let levels=Array.make size 0 in
    Array.iteri (fun level block->levels.(block)<-level) order;
    let coordinates=Array.mapi (fun p block->levels.(block),slots.(p)) blocks in
    Some ({widths=reorder widths;initial=reorder initial;actions=reorder actions;
      classes=ranges;renamings=[];resources=[]},coordinates)
  with Invalid_partition -> None

let rename_arcs slots arcs =
  List.map (fun (i,n)->slots.(i),n) arcs |> List.sort compare

let rename_firing slots firing =
  {guard=rename_arcs slots firing.guard;delta=rename_arcs slots firing.delta}

let renamed_actions shared local actions =
  List.map (fun action->
    {shared=rename_firing shared action.shared;
     local=List.map (rename_firing local) action.local |> List.sort compare}
  ) actions |> List.sort compare

let verifies_renaming ~check plan slots =
  Array.for_all (fun class_->
    check ();
    let first=slots.(class_.first) in
    let rec same level=
      level=class_.after || (slots.(level)=first && same (level+1)) in
    same (class_.first+1)
  ) plan.classes &&
  let matches level=
    check ();
    rename_arcs slots.(level) plan.initial.(level)=plan.initial.(level) &&
    renamed_actions slots.(0) slots.(level) plan.actions.(level)=plan.actions.(level) in
  matches 0 && Array.for_all (fun class_->matches class_.first) plan.classes

let project_renaming ~check plan coordinates permutation =
  let exception Invalid in
  let slots=Array.map (fun width->Array.make width (-1)) plan.widths in
  let classes=Array.make (Array.length plan.widths) 0 in
  Array.iter(fun class_->
    Array.fill classes class_.first (class_.after-class_.first) class_.first)plan.classes;
  try
    Array.iteri (fun p q->
      check ();
      if q<0 || q>=Array.length coordinates then raise Invalid;
      let block,slot=coordinates.(p) and other,dst=coordinates.(q) in
      (* A permutation of complete residents inside an exchangeable
         class is already absorbed by its sorted tuple or histogram. *)
      if classes.(block)<>classes.(other) || permutation.(q)<>p then raise Invalid;
      slots.(block).(slot)<-dst
    ) permutation;
    if Array.for_all2 (=) slots.(0) (Array.init plan.widths.(0) Fun.id) ||
       not(verifies_renaming ~check plan slots) then None
    else Some {shared_slots=slots.(0);local_slots=slots}
  with Invalid -> None

(* Derive a local place map from the incidence relative to the proposed
   interface map. Matching colors are candidates; the complete action set
   is compared before any map can be used. *)
let infer_local_slots ~check plan level shared =
  let width=plan.widths.(level) and actions=plan.actions.(level) in
  let initial=Array.init width (fun i->Petri.Arcs.weight i plan.initial.(level)) in
  let left=List.concat_map (fun action->List.map (fun local->action.shared,local) action.local) actions
  and right=List.concat_map (fun action->
    List.map (fun local->rename_firing shared action.shared,local) action.local) actions in
  let signatures terms colors =
    let adjacent=Array.make width [] in
    List.iter (fun (guard,local)->
      check ();
      let colored arcs=List.map (fun (p,n)->colors.(p),n) arcs |> List.sort compare in
      let signature=guard,colored local.guard,colored local.delta in
      let record kind (p,n)=adjacent.(p)<-(kind,n,signature)::adjacent.(p) in
      List.iter (record true) local.guard;
      List.iter (record false) local.delta
    ) terms;
    Array.mapi (fun i incident->colors.(i),List.sort compare incident) adjacent in
  let initial_colors=Hashtbl.create 8 in
  let colors=Array.map (fun tokens->Symmetry.intern initial_colors tokens) initial in
  let rec refine rounds source target previous =
    if rounds=0 then source,target else
      let keys=Hashtbl.create previous in
      let a=Array.map (Symmetry.intern keys) (signatures right source) in
      let b=Array.map (Symmetry.intern keys) (signatures left target) in
      let size=Hashtbl.length keys in
      if size=previous then a,b else refine (rounds-1) a b size in
  let source,target=refine 6 colors colors (Hashtbl.length initial_colors) in
  let available=Hashtbl.create width in
  let mapping=Array.mapi (fun p c->if c=target.(p) then p else -1) source in
  Array.iteri (fun p c->
    if mapping.(p)= -1 then
      Hashtbl.replace available c (p::Option.value ~default:[] (Hashtbl.find_opt available c))
  ) target;
  let exception Unmatched in
  try
    Array.iteri (fun p c->
      if mapping.(p)= -1 then match Hashtbl.find_opt available c with
      | Some(q::rest)->mapping.(p)<-q;Hashtbl.replace available c rest
      | _->raise Unmatched
    ) source;
    Some mapping
  with Unmatched->None

let structural_renamings ~check plan =
  let shared_width=plan.widths.(0) in
  let candidates=ref [] in
  let remaining=ref 64 and i=ref 0 in
  while !i<shared_width && !remaining>0 do
    let j=ref (!i+1) in
    while !j<shared_width && !remaining>0 do
      let a= !i and b= !j in
      decr remaining;
      if Z.equal (Petri.Arcs.weight a plan.initial.(0))
                 (Petri.Arcs.weight b plan.initial.(0)) then begin
        check ();
        let shared=Array.init shared_width (fun p->if p=a then b else if p=b then a else p) in
        let maps=Array.map (fun n->Array.init n Fun.id) plan.widths in
        maps.(0)<-shared;
        let found=Array.for_all (fun class_->
          match infer_local_slots ~check plan class_.first shared with
          | None->false
          | Some local->
            Array.fill maps class_.first (class_.after-class_.first) local;
            true
        ) plan.classes in
        if found && verifies_renaming ~check plan maps then
          candidates:={shared_slots=shared;local_slots=maps}::!candidates
      end;
      incr j
    done;
    incr i
  done;
  List.rev !candidates

(* Recover resource columns from a chain of certified adjacent swaps.
   At each level, prove that the columns are disjoint and that each
   generator exchanges whole columns in the same orientation. *)
let with_renaming_groups ~check plan groups =
  let occupied=Array.map (fun width->Array.make width false) plan.widths in
  let family chain =
    let exception Mismatch in
    try
      let chain=Array.of_list chain in
      if Array.length chain=0 then raise Mismatch;
      let count=Array.length chain+1 in
      let columns=Array.mapi (fun level width->
        check ();
        let map g=if level=0 then g.shared_slots else g.local_slots.(level) in
        let first=map chain.(0) in
        let initial=List.init width Fun.id |> List.filter (fun i->
          first.(i)<>i &&
          (if count=2 then i<first.(i) else let next=map chain.(1) in next.(i)=i))
          |> Array.of_list in
        let result=Array.make count initial in
        for i=1 to count-1 do
          result.(i)<-Array.map (Array.get (map chain.(i-1))) result.(i-1)
        done;
        let used=Array.copy occupied.(level) in
        Array.iter (Array.iter (fun i->
          if used.(i) then raise Mismatch;
          used.(i)<-true)) result;
        Array.iteri (fun i actual->
          let expected=Array.init width Fun.id in
          Array.iter2 (fun p q->expected.(p)<-q;expected.(q)<-p) result.(i) result.(i+1);
          if expected<>map actual then raise Mismatch
        ) chain;
        result
      ) plan.widths in
      if Array.length columns.(0).(0)=0 then None else begin
        Array.iteri (fun level->Array.iter (Array.iter (fun i->occupied.(level).(i)<-true))) columns;
        Some {columns}
      end
    with Mismatch -> None in
  let resources=List.filter_map family groups in
  {plan with renamings=List.concat groups;resources}

let single_swaps ~check plan renamings =
  with_renaming_groups ~check plan (List.map (fun swap->[swap]) renamings)

let swap_chains proposal remaining labels =
  let rec scan remaining chain = function
    | a::(b::_ as rest) when remaining>0 ->
      (match proposal a b with
       | Some generator->scan (remaining-1) (generator::chain) rest
       | None->List.rev chain::scan (remaining-1) [] rest)
    | _-> [List.rev chain] in
  scan remaining [] labels |> List.filter ((<>) [])

let numeric_renaming_groups ~check (net : Petri.t) plan frames =
  let names=Hashtbl.create (Array.length frames) and templates=Hashtbl.create 32 in
  let parts=Array.mapi (fun i (p : Petri.place)->
    check ();
    Hashtbl.add names p.id i;
    let literals,numbers=Symmetry.identifier_parts p.id in
    let columns=match Hashtbl.find_opt templates literals with
      | Some columns->columns
      | None->
        let columns=Array.make (Array.length numbers) [] in
        Hashtbl.add templates literals columns;
        columns in
    Array.iteri (fun i label->columns.(i)<-label::columns.(i)) numbers;
    literals,numbers
  ) net.places in
  Hashtbl.iter (fun _ columns->
    Array.iteri (fun i labels->columns.(i)<-List.sort_uniq String.compare labels) columns
  ) templates;
  let domains=Hashtbl.create 16 in
  Array.iteri (fun p (literals,_)->
    if fst frames.(p)=0 then
      Array.iter (function []|[_]->() | labels->Hashtbl.replace domains labels ())
        (Hashtbl.find templates literals)
  ) parts;
  let swaps labels =
    let columns=Array.map (fun (literals,_)->Array.map ((=) labels) (Hashtbl.find templates literals)) parts in
    let proposal a b =
      let map=Array.mapi (fun p (literals,numbers)->
        let next=Array.mapi (fun i label->
          if not columns.(p).(i) then label
          else if label=a then b else if label=b then a else label
        ) numbers in
        if next=numbers then p else
          let name=String.concat "" (List.mapi (fun i literal->
            if i<Array.length next then literal^next.(i) else literal
          ) literals) in
          Option.value ~default:(-1) (Hashtbl.find_opt names name)
      ) parts in
      project_renaming ~check plan frames map in
    swap_chains proposal 24 labels in
  Hashtbl.to_seq_keys domains |> List.of_seq |> List.sort compare
  |> List.filteri (fun i _->i<8) |> List.concat_map swaps

let detect_renamings ~check net plan frames =
  let groups=numeric_renaming_groups ~check net plan frames in
  if groups=[] then single_swaps ~check plan (structural_renamings ~check plan)
  else with_renaming_groups ~check plan groups

let prepare ~check net blocks =
  Option.map (fun (plan,frames)->detect_renamings ~check net plan frames)
    (prepare_frames ~check net blocks)

let from_colored ~check (net : Petri.t) path =
  try
    let open Colored_pnml.Model in
    let model = Colored_input.load ~check path in
    let places = Hashtbl.create (Array.length model.places) in
    Array.iter (fun (p : place) ->
      Hashtbl.add places p.id (match p.sort.domain with Product parts->parts | _->[|p.sort|])
    ) model.places;
    let names=Hashtbl.create (Array.length net.places) in
    let coordinates = Array.mapi (fun index (p : Petri.place) ->
      check ();
      Hashtbl.add names p.id index;
      match String.split_on_char '_' p.id with
      | base :: coordinates ->
        Option.map (fun sorts->base,Array.of_list coordinates,sorts) (Hashtbl.find_opt places base)
      | _ -> None
    ) net.places in
    let first=Array.map (fun coordinate->Option.bind coordinate (fun (_,labels,sorts)->
      if Array.length labels=0 then None else
        Option.bind (int_of_string_opt labels.(0)) (fun i->
          if i>=0 && i<sorts.(0).size then Some (sorts.(0).name,i) else None)
    )) coordinates in
    let counts = Hashtbl.create 16 in
    Array.iter (Option.iter (fun (sort,_) ->
      Hashtbl.replace counts sort (1 + Option.value ~default:0 (Hashtbl.find_opt counts sort))
    )) first;
    Hashtbl.to_seq counts |> List.of_seq
    |> List.sort (fun (a,n) (b,m) -> let size=Int.compare m n in if size=0 then String.compare a b else size)
    |> List.find_map (fun (sort, _) ->
      let blocks = Array.map (function
        | Some (name,i) when name=sort -> i+1
        | _ -> 0
      ) first in
      match prepare_frames ~check net blocks with
      | Some (plan,frames) ->
        (* The interface plus one block should be substantially smaller
           than the full net to justify maintaining a decision diagram. *)
        let largest = Array.fold_left max 0 plan.widths in
        if plan.widths.(0) + largest >= Array.length blocks / 2 then None
        else begin
          let domains=Hashtbl.create 16 in
          Array.iteri (fun p coordinate->
            if fst frames.(p)=0 then Option.iter (fun (_,labels,sorts)->
              Array.iteri (fun i sort->
                if i<Array.length labels && sort.size>1 then Hashtbl.replace domains sort.name ()
              ) sorts
            ) coordinate
          ) coordinates;
          let swaps domain =
            let labels=Hashtbl.create 16 in
            let affected=Array.to_list(Array.mapi (fun p coordinate->
              Option.bind coordinate (fun (base,values,sorts)->
                let columns=Array.to_list(Array.mapi (fun i sort->i,sort) sorts)
                  |> List.filter_map (fun (i,sort)->
                    if sort.name=domain && i<Array.length values then begin
                      Hashtbl.replace labels values.(i) ();
                      Some i
                    end else None) in
                if columns=[] then None else Some(p,base,values,columns))
            ) coordinates) |> List.filter_map Fun.id in
            let proposal a b =
              let map=Array.init (Array.length frames) Fun.id in
              List.iter (fun (p,base,values,columns)->
                if List.exists (fun i->values.(i)=a || values.(i)=b) columns then begin
                  let next=Array.copy values in
                  List.iter (fun i->
                    if next.(i)=a then next.(i)<-b else if next.(i)=b then next.(i)<-a
                  ) columns;
                  let label=base^"_"^String.concat "_" (Array.to_list next) in
                  map.(p)<-Option.value ~default:(-1) (Hashtbl.find_opt names label)
                end
              ) affected;
              project_renaming ~check plan frames map in
            swap_chains proposal 24
              (Hashtbl.to_seq_keys labels |> List.of_seq |> List.sort String.compare) in
          let groups=Hashtbl.to_seq_keys domains |> List.of_seq |> List.sort String.compare
            |> List.concat_map swaps in
          Some (if groups=[] then single_swaps ~check plan (structural_renamings ~check plan)
                else with_renaming_groups ~check plan groups)
        end
      | None -> None)
  with Colored_pnml.Model.Unsupported _ | Status.Error((Status.Invalid_input | Status.Unsupported),_) -> None

let discover_residents ~check (net : Petri.t) =
  let templates=Hashtbl.create 32 in
  let parts=Array.map(fun (place:Petri.place)->
    check();
    let literals,numbers=Symmetry.identifier_parts place.id in
    let columns=match Hashtbl.find_opt templates literals with
      | Some cols->cols
      | None->
        let cols=Array.make (Array.length numbers) [] in
        Hashtbl.add templates literals cols;cols in
    Array.iteri(fun i value->columns.(i)<-value::columns.(i))numbers;
    columns,numbers)net.places in
  let candidates=Hashtbl.create 16 in
  Hashtbl.iter(fun _ columns->Array.iteri(fun i values->
    let labels=List.sort_uniq String.compare values in
    columns.(i)<-labels;
    if List.length labels>=8 then
      Hashtbl.replace candidates labels
        (List.length values+Option.value ~default:0 (Hashtbl.find_opt candidates labels)))columns)templates;
  Hashtbl.to_seq candidates |> List.of_seq
  |> List.sort(fun (a,n) (b,m)->match Int.compare m n with 0->compare a b | order->order)
  |> List.filteri(fun i _->i<6)
  |> List.find_map(fun (labels,_)->
    let indices=Hashtbl.create (List.length labels) in
    List.iteri(fun i label->Hashtbl.add indices label (i+1))labels;
    let blocks=Array.map(fun (columns,values)->
      let matches=Array.to_list(Array.mapi(fun i column->
        if column=labels then Some(Hashtbl.find indices values.(i)) else None)columns)
        |> List.filter_map Fun.id |> List.sort_uniq Int.compare in
      match matches with [block]->block | _->0)parts in
    match prepare_frames ~check net blocks with
    | Some(plan,_) when Array.exists(fun c->c.after-c.first>=8)plan.classes &&
        plan.widths.(0)+Array.fold_left max 0 (Array.sub plan.widths 1 (Array.length plan.widths-1))
          <= Array.length blocks / 2 ->Some plan
    | _->None)

let discover ~check ?colored ?(permutations=[]) (net : Petri.t) =
  let structural () =
    let n=Array.length net.places in
    let graph=Symmetry.graph ~check ~observed:(Array.make n false) net in
    let counts=Hashtbl.create 32 in
    for p=0 to n-1 do
      let color=graph.colors.(p) in
      Hashtbl.replace counts color (1+Option.value ~default:0 (Hashtbl.find_opt counts color))
    done;
    let partition extra promoted =
      let blocks=Array.init n (fun p->
        let color=graph.colors.(p) in
        if Hashtbl.find counts color=1 || List.mem color extra then 0 else -1) in
      List.iter(fun p->blocks.(p)<-0)promoted;
      let seen_transitions=Array.make (Array.length net.transitions) false and block=ref 0 in
      let largest=ref 0 and widest=ref 0
      and shared=Array.fold_left (fun k b->if b=0 then k+1 else k) 0 blocks in
      for seed=0 to n-1 do
        check ();
        if blocks.(seed)= -1 then begin
          incr block;
          let pending=Queue.create () and size=ref 0 in
          let push p=if blocks.(p)= -1 then begin
            blocks.(p)<- !block;incr size;Queue.push p pending
          end in
          push seed;
          while not(Queue.is_empty pending) do
            check ();
            List.iter (fun (_,_,vertex)->
              if not seen_transitions.(vertex-n) then begin
                seen_transitions.(vertex-n)<-true;
                List.iter (fun (_,_,p)->push p) graph.edges.(vertex)
              end
            ) graph.edges.(Queue.take pending)
          done;
          if !size> !largest then begin largest:= !size;widest:= !block end
        end
      done;
      if !block<2 || shared+ !largest>=n then None
      else Some((shared+ !largest,!largest),blocks,!widest,extra,promoted) in
    let frequency=Hashtbl.create 32 in
    for p=0 to n-1 do
      let color=graph.colors.(p) in
      Hashtbl.replace frequency color
        (List.length graph.edges.(p)+Option.value ~default:0 (Hashtbl.find_opt frequency color))
    done;
    let extra=Hashtbl.to_seq frequency |> List.of_seq |> List.filter (fun (color,_)->
      let size=Hashtbl.find counts color in size>=2 && size<=max 2 (n/3))
      |> List.sort (fun (a,n) (b,m)->let cmp=Int.compare m n in if cmp=0 then Int.compare a b else cmp)
      |> List.filteri (fun i _->i<6) |> List.map fst in
    let combinations=[] :: List.map (fun color->[color]) extra @ [extra] in
    let rank (a,_,_,_,_) (b,_,_,_,_) = compare a b in
    let partitions=List.filter_map(fun extra->partition extra [])combinations |> List.sort rank in
    (* Promote separator candidates only inside the largest block. Moving
       places to the interface retains guards and effects for every marking,
       including after the interface changes. *)
    let refine ((_,width),blocks,widest,extra,promoted) =
      if width<64 then [] else
      let classes=Hashtbl.create 32 in
      Array.iteri(fun p block->if block=widest then
        let color=graph.colors.(p) in
        let places,degree=Option.value ~default:([],0)(Hashtbl.find_opt classes color) in
        Hashtbl.replace classes color (p::places,degree+List.length graph.edges.(p)))blocks;
      Hashtbl.fold(fun color (places,degree) candidates->
        if List.length places>width/4 then candidates else (degree,color,places)::candidates)classes []
      |> List.sort(fun (a,c,_) (b,d,_)->let ranked=Int.compare b a in if ranked=0 then Int.compare c d else ranked)
      |> List.filteri(fun i _->i<6)
      |> List.filter_map(fun (_,_,separator)->partition extra (separator @ promoted)) in
    let refined=List.filteri(fun i _->i<3)partitions |> List.concat_map refine |> List.sort rank in
    let refined_again=List.filteri(fun i _->i<2)refined |> List.concat_map refine in
    let partitions=List.sort rank (partitions @ refined @ refined_again) in
    let with_interface_symmetry (_,blocks,_,extra,promoted)=
      List.filter_map(fun map->
        let promoted=Array.fold_left(fun (i,places) block->
          i+1,(if block=0 && blocks.(map.(i))<>0 then map.(i)::places else places))
          (0,promoted)blocks |> snd in
        partition extra promoted)permutations in
    let symmetrical=List.filteri(fun i _->i<2)partitions |> List.concat_map with_interface_symmetry in
    let partitions=List.sort rank (partitions @ symmetrical) in
    let make_plan blocks=
      let observed=Array.map ((=) 0) blocks in
      let graph=Symmetry.graph ~check ~observed net in
      prepare_frames ~check ~roles:graph.colors net blocks in
    let best_frame=match partitions with ((frame,_),_,_,_,_)::_->frame | []->n in
    let certified=List.filteri(fun i _->i<8)partitions |> List.find_map(fun ((frame,_),blocks,_,_,_)->
      if permutations=[] || frame>best_frame+best_frame/4 then None else
      Option.bind (make_plan blocks)(fun (plan,frames)->
        let maps=List.filter_map(project_renaming ~check plan frames)permutations in
        if maps=[] then None else Some(single_swaps ~check plan maps))) in
    match certified with Some _->certified | None->
    List.find_map (fun (_,blocks,_,_,_)->
      Option.map (fun (plan,frames)->detect_renamings ~check net plan frames)
        (make_plan blocks)
    ) partitions in
  match discover_residents ~check net with
  | Some _ as result->result
  | None->match Option.bind colored (from_colored ~check net) with
    | Some _ as result->result
    | None->structural ()

let max_local_width plan =
  Array.fold_left max 0 (Array.sub plan.widths 1 (Array.length plan.widths-1))

let prefer_histograms plan =
  Array.exists(fun c->c.after-c.first>=32)plan.classes

let profitable plan =
  plan.widths.(0)+max_local_width plan <= Array.fold_left (+) 0 plan.widths / 2 &&
  (plan.renamings<>[] || Array.exists (fun c->c.after-c.first>1) plan.classes)

let diagnostics plan =
  let max_local = max_local_width plan in
  ["interface_places",`Int plan.widths.(0);
   "local_blocks",`Int (Array.length plan.widths-1);
   "exchangeable_classes",`List (Array.to_list plan.classes |> List.map (fun c->`Int(c.after-c.first)));
   "interface_renamings",`Int (List.length plan.renamings);
   "resource_orbits",`List (List.map (fun family->`Int(Array.length family.columns.(0))) plan.resources);
   "local_closure",`String "adaptive";
   "max_local_places",`Int max_local;
   "max_transition_frame_places",`Int (max_local+plan.widths.(0))]

