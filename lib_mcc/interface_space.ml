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

type diagram = { id : int; encoding : int; level : int; edges : (int * diagram) list; hash : int }

module Nodes = Weak.Make(struct
  type t = diagram
  let equal a b =
    a.level=b.level && a.encoding=b.encoding &&
    List.equal (fun (x,u) (y,v)->x=y && u.id=v.id) a.edges b.edges
  let hash n = n.hash
end)

type encoding = Auto | Tuples | Histograms

type image_sample = {
  seconds : float;
  nodes : int;
  work : int;
  bytes : float;
  renaming : float;
}

type encoding_probe = {
  class_ : block_class;
  mutable last_sample : (int * image_sample) option;
  mutable samples : int;
}

type result = {
  states : Z.t;
  deadlocks : Z.t;
  rounds : int;
  nodes : int;
  peak_interned_nodes : int;
  reused_interface_slices : int;
  canonicalized_interface_outputs : int;
  skipped_symmetric_outputs : int;
  saturation_fallback : string option;
  histogram_classes : int list;
  encoding_trials : Yojson.Safe.t list;
  local_closures : Yojson.Safe.t list;
  action_profiles_built : int;
  action_profiles_reused : int;
}

type checkpoint = {
  round : int;
  phase : string;
  peak_interned_nodes : int;
  nodes_allocated : int;
  frontier_interface_markings : int;
  interned_values : int;
  reused_interface_slices : int;
  canonicalized_interface_outputs : int;
  skipped_symmetric_outputs : int;
  saturation_fallback : string option;
  histogram_classes : int list;
  encoding_trials : Yojson.Safe.t list;
  local_closures : Yojson.Safe.t list;
  action_profiles_built : int;
  action_profiles_reused : int;
}

type closure_cost = { mutable searches : int; mutable markings : int; mutable elapsed : float }

type relation = {
  index : int;
  changes : bool;
  effects : firing list;
  at_slot : firing list Int_map.t;
  unguarded : firing list;
  cache : (int, int list) Hashtbl.t;
}

let enabled firing marking =
  List.for_all (fun (slot,needed)->Z.geq (Petri.Arcs.weight slot marking) needed) firing.guard

let rec update marking delta = match marking,delta with
  | xs,[] | [],xs -> xs
  | (i,n)::tail,(j,d)::rest ->
    if i<j then (i,n)::update tail delta
    else if j<i then (j,d)::update marking rest
    else
      let next = Z.add n d in
      if Z.equal next Z.zero then update tail rest else (i,next)::update tail rest

let solve ?(saturation_budget=300_000) ?(encoding=Auto) ?(probe_round=8) ~check ~memory ~progress plan =
  let last = Array.length plan.widths in
  let empty={id=0;encoding=(-1);level=(-1);edges=[];hash=0}
  and terminal={id=1;encoding=(-1);level=last;edges=[];hash=1} in
  let nodes=Nodes.create 4096 and next_id=ref 2 and peak=ref 0 in
  let generation=ref 0 and next_generation=ref 0 in
  let histogram=Array.make last false in
  (* All classes keep their logical resident levels. An occupied histogram
     coordinate skips as many levels as its multiplicity. Interface keys
     and uncompressed class keys remain plain marking IDs. *)
  let radix=1+Array.fold_left (fun n c->max n (c.after-c.first)) 0 plan.classes in
  let encode label count =
    if label>(max_int-count)/radix then
      Status.fail Status.Unsupported "local marking index exceeds histogram edge capacity";
    label*radix+count in
  let unpack level key =
    if histogram.(level) then key/radix,key mod radix else key,1 in
  let set_histogram class_ enabled =
    Array.fill histogram class_.first (class_.after-class_.first) enabled in
  if encoding=Histograms then Array.iter (fun c->set_histogram c (c.after-c.first>1)) plan.classes;
  let words=memory/(Sys.word_size/8) in
  let exception Saturation_budget in
  let operations=ref 0 and expansion_limit=ref None and heartbeat=ref ignore
  and measure_renames=ref false and rename_seconds=ref 0. in
  let tick () =
    incr operations;
    (match !expansion_limit with
     | Some (node_limit,work_limit,deadline) ->
       if !next_id>=node_limit || !operations>=work_limit ||
          (!operations land 4095=0 && Unix.gettimeofday ()>=deadline)
       then raise Saturation_budget
     | _->());
    if !operations land 4095=0 then begin
      check ();
      !heartbeat ();
      if (Gc.quick_stat()).heap_words >= words / 4 * 3 then begin
        Gc.full_major ();
        if (Gc.stat()).live_words >= words / 4 * 3 then
          Status.fail Status.Out_of_memory "interface decision diagram reached the heap budget"
      end
    end in
  let intern_at encoding level edges =
    if edges=[] then empty else begin
      tick ();
      let hash=List.fold_left (fun h (label,child)->(h*65599) lxor (label*31+child.id))
        (level*31+encoding) edges in
      let candidate={id= !next_id;encoding;level;edges;hash} in
      let node=Nodes.merge nodes candidate in
      if node==candidate then incr next_id;
      node
    end in
  let intern level edges=intern_at !generation level edges in
  (* Marking values are interned in one dictionary: the level supplies their
     meaning, while all local relations use the same relative slot indices. *)
  let value_ids=Hashtbl.create 4096 and values=Dynarray.create () in
  let value marking = match Hashtbl.find_opt value_ids marking with
    | Some id -> id
    | None ->
      let id=Dynarray.length values in
      Dynarray.add_last values marking;Hashtbl.add value_ids marking id;id in
  let get = Dynarray.get values in
  let relations=Hashtbl.create 128 in
  let relation effects = match Hashtbl.find_opt relations effects with
    | Some r -> r
    | None ->
      let at_slot,unguarded=List.fold_left (fun (index,rest) firing ->
        match firing.guard with
        | [] -> index,firing::rest
        | (i,_)::_ ->
          Int_map.update i (fun previous -> Some (firing::Option.value ~default:[] previous)) index,rest
      ) (Int_map.empty,[]) effects in
      let r={index=Hashtbl.length relations;effects;
        changes=List.exists (fun firing->firing.delta<>[]) effects;
        at_slot;unguarded;cache=Hashtbl.create 16} in
      Hashtbl.add relations effects r;r in
  let actions=Array.map (List.map (fun action->action.shared,relation action.local)) plan.actions in
  let targets r source = match Hashtbl.find_opt r.cache source with
    | Some result -> result
    | None ->
      tick ();
      let marking=get source in
      let apply acc firing =
        if enabled firing marking then value (update marking firing.delta)::acc else acc in
      let result = List.fold_left (fun acc (i,_) ->
        match Int_map.find_opt i r.at_slot with
        | None -> acc
        | Some effects -> List.fold_left apply acc effects
      ) (List.fold_left apply [] r.unguarded) marking |> List.sort_uniq Int.compare in
      Hashtbl.add r.cache source result;result in
  let union_cache=Hashtbl.create 4096 and diff_cache=Hashtbl.create 4096 in
  let memo cache key f = match Hashtbl.find_opt cache key with
    | Some value -> value
    | None ->
      tick ();
      let value=f() in Hashtbl.add cache key value;value in
  let cache_entries=max 1024 (memory / 8192) in
  let temporary cache key f = match Hashtbl.find_opt cache key with
    | Some value -> value
    | None ->
      if Hashtbl.length cache >= cache_entries then Hashtbl.reset cache;
      memo cache key f in
  let rec union a b =
    if a.id=b.id || b.id=0 then a else if a.id=0 then b
    else
      let ()=assert (a.level=b.level && a.encoding=b.encoding) in
      let key=if a.id<b.id then a.id,b.id else b.id,a.id in
      temporary union_cache key (fun ()->
        let rec merge a b = match a,b with
          | xs,[] | [],xs -> xs
          | (x,u)::xs,(y,v)::ys ->
            if x<y then (x,u)::merge xs b
            else if y<x then (y,v)::merge a ys
            else (x,union u v)::merge xs ys in
        intern a.level (merge a.edges b.edges)) in
  let rec diff a b =
    if a.id=b.id || a.id=0 then empty else if b.id=0 then a
    else temporary diff_cache (a.id,b.id) (fun ()->
      assert (a.level=b.level && a.encoding=b.encoding);
      let rec subtract a b = match a,b with
        | [],_ -> []
        | xs,[] -> xs
        | (x,u)::xs,(y,v)::ys ->
          if x<y then (x,u)::subtract xs b
          else if y<x then subtract a ys
          else let child=diff u v in
            if child.id=0 then subtract xs ys else (x,child)::subtract xs ys in
      intern a.level (subtract a.edges b.edges)) in
  let add label branch map =
    if branch.id=0 then map else
      Int_map.update label (function None->Some branch | Some other->Some (union other branch)) map in
  let initial_diagram ()=
    let suffix=Array.fold_right (fun c child->
      let label=value plan.initial.(c.first) in
      if histogram.(c.first) then intern c.first [encode label (c.after-c.first),child]
      else begin
        let tail=ref child in
        for level=c.after-1 downto c.first do tail:=intern level [label,!tail] done;
        !tail
      end
    ) plan.classes terminal in
    intern 0 [value plan.initial.(0),suffix] in
  let initial=initial_diagram () in
  let ends=Array.make last 1 in
  Array.iter (fun c->Array.fill ends c.first (c.after-c.first) c.after) plan.classes;
  (* A path within a class is a sorted multiset. Inserting a value only
     shifts the labels it passes and leaves the next class intact. *)
  let insertion_cache=Hashtbl.create 1024 in
  let rec insert after label node =
    if node.id=0 then empty
    else if node.level=after then intern (node.level-1) [label,node]
    else match node.edges with
      | (head,_)::_ when label<=head -> intern (node.level-1) [label,node]
      | _ ->
        temporary insertion_cache (after,label,node.id) (fun ()->
          let rec shift = function
            | (other,child)::tail when other<label -> (other,insert after label child)::shift tail
            | [] -> []
            | tail -> [label,intern node.level tail] in
          intern (node.level-1) (shift node.edges)) in
  let histogram_insertions=Hashtbl.create 1024 in
  let rec insert_count after label count node =
    if node.id=0 || count=0 then node
    else if node.level=after then intern (node.level-count) [encode label count,node]
    else temporary histogram_insertions (after,label,count,node.id) (fun ()->
      let rec smaller = function
        | (key,child)::tail when key/radix<label -> (key,insert_count after label count child)::smaller tail
        | tail->equal [] tail
      and equal matched = function
        | (key,child)::tail when key/radix=label ->
          equal ((encode label (count+key mod radix),child)::matched) tail
        | [] -> List.rev matched
        | tail -> (encode label count,intern node.level tail)::List.rev matched in
      intern (node.level-count) (smaller node.edges)) in
  let insert_edge after label count node =
    if node.id=0 then empty
    else if histogram.(node.level-count) then insert_count after label count node
    else insert after label node in
  let renamed_nodes=Hashtbl.create 1024 and reused_slices=ref 0
  and canonicalized_outputs=ref 0 and skipped_outputs=ref 0 in
  let local_renamings=Hashtbl.create 32 in
  let local_renaming maps = memo local_renamings maps (fun ()->
    let index=Hashtbl.length local_renamings in
    let local_by_level=Array.make last None in
    Array.iteri (fun i class_->
      let slots=maps.(i) in
      if not(Array.for_all2 (=) slots (Array.init (Array.length slots) Fun.id)) then begin
        let cache=Hashtbl.create 128 in
        let local label=memo cache label (fun ()->value (rename_arcs slots (get label))) in
        Array.fill local_by_level class_.first (class_.after-class_.first) (Some local)
      end
    ) plan.classes;
    let rec rename node =
      if node.id<=1 then node else
        temporary renamed_nodes (index,node.id) (fun ()->
          match local_by_level.(node.level) with
          | None->intern node.level (List.map (fun (label,child)->label,rename child) node.edges)
          | Some local->
            List.fold_left (fun result (label,child)->
              let label,count=unpack node.level label in
              union result (insert_edge ends.(node.level) (local label) count (rename child))
            ) empty node.edges) in
    if Array.for_all Option.is_none local_by_level then Fun.id else
      fun node->
        if not !measure_renames then rename node else
          let start=Unix.gettimeofday () in
          let result=rename node in
          rename_seconds:= !rename_seconds+.(Unix.gettimeofday ()-.start);
          result) in
  let renamings=if plan.resources<>[] then [] else List.map (fun map->
    let shared_cache=Hashtbl.create 128 in
    let shared label=memo shared_cache label (fun ()->value (rename_arcs map.shared_slots (get label))) in
    shared,local_renaming (Array.map (fun c->map.local_slots.(c.first)) plan.classes)
  ) plan.renamings in
  let identity n=Array.init n Fun.id in
  let copy_columns into columns order =
    Array.iteri (fun source target->
      if source<>target then
        Array.iter2 (fun p q->into.(p)<-q) columns.(source) columns.(target)
    ) order in
  let transport orders =
    let maps=Array.map (fun c->
      let slots=identity plan.widths.(c.first) in
      List.iter (fun (family,order)->copy_columns slots family.columns.(c.first) order) orders;
      slots
    ) plan.classes in
    local_renaming maps in
  let column_values shared family =
    Array.map (Array.map (fun p->Petri.Arcs.weight p shared)) family.columns.(0) in
  let canonical_cache=Hashtbl.create 128 in
  let canonical label = memo canonical_cache label (fun ()->
    let marking=get label in
    let orders=List.filter_map (fun family->
      let columns=column_values marking family in
      let sorted=Array.init (Array.length columns) Fun.id in
      Array.stable_sort (fun a b->compare columns.(a) columns.(b)) sorted;
      let order=identity (Array.length sorted) in
      Array.iteri (fun next old->order.(old)<-next) sorted;
      if Array.for_all2 (=) order (identity (Array.length order)) then None
      else Some (family,order)
    ) plan.resources in
    if orders=[] then label,Fun.id else begin
      let shared=identity plan.widths.(0) in
      List.iter (fun (family,order)->copy_columns shared family.columns.(0) order) orders;
      value (rename_arcs shared marking),transport orders
    end) in
  let stabilizers=Hashtbl.create 64 in
  let stabilizer label= memo stabilizers label (fun ()->
    let marking=get label in
    List.concat_map (fun family->
      let columns=column_values marking family in
      List.init (Array.length columns-1) Fun.id |> List.filter_map (fun i->
        if columns.(i)<>columns.(i+1) then None else
          let order=Array.init (Array.length columns) (fun j->if i=j then i+1 else if i+1=j then i else j) in
          Some (transport [family,order]))
    ) plan.resources) in
  let interface_weight =
    let max_size=List.fold_left (fun n family->max n (Array.length family.columns.(0))) 0 plan.resources in
    let factorial=Array.make (max_size+1) Z.one in
    for i=1 to max_size do factorial.(i)<-Z.mul factorial.(i-1) (Z.of_int i) done;
    let weights=Hashtbl.create 64 in
    fun label->memo weights label (fun ()->
      let marking=get label in
      List.fold_left (fun weight family->
        let columns=column_values marking family in
        let rec denominator i run total =
          if i=Array.length columns then Z.mul total factorial.(run)
          else if columns.(i)=columns.(i-1) then denominator (i+1) (run+1) total
          else denominator (i+1) 1 (Z.mul total factorial.(run)) in
        Z.mul weight (Z.divexact factorial.(Array.length columns) (denominator 1 1 Z.one))
      ) Z.one plan.resources) in
  (* Every frontier and reached set is invariant under the certified
     renamings. Evaluate one slice per interface orbit and transport its
     result into the other slices. Stabilizers stay in the local diagram. *)
  let by_interface ?reached root evaluate =
    let output=ref Int_map.empty in
    let append image=Int_map.iter (fun label branch->output:=add label branch !output) image in
    (match reached with
    | Some reached when plan.resources<>[]->
      let pending=ref Int_map.empty in
      List.iter (fun (source,suffix)->
        Int_map.iter (fun label branch->
          if source=label then output:=add label branch !output
          else begin
            let representative,rename=canonical label in
            if representative<>label then incr canonicalized_outputs;
            pending:=add representative (rename branch) !pending
          end
        ) (evaluate source suffix)
      ) root.edges;
      let previous=Int_map.of_list reached.edges in
      Int_map.iter (fun label branch->
        let known=Option.value ~default:empty (Int_map.find_opt label previous) in
        let swaps=stabilizer label in
        let rec close covered frontier =
          if frontier.id=0 then covered else
            let image=List.fold_left (fun acc rename->union acc (rename frontier)) empty swaps in
            let next=diff (diff image covered) known in
            close (union covered next) next in
        let fresh=diff branch known in
        output:=add label (close fresh fresh) !output
      ) !pending
    | _ when renamings=[] ->
      List.iter (fun (label,suffix)->append (evaluate label suffix)) root.edges
    | _ ->
      let present=Hashtbl.create 128 and seen=Hashtbl.create 128 in
      List.iter (fun (label,_)->Hashtbl.add present label ()) root.edges;
      let pending=Queue.create () in
      List.iter (fun (label,suffix)->
        if not(Hashtbl.mem seen label) then begin
          let root_image=evaluate label suffix in
          Hashtbl.add seen label ();
          Queue.push (label,root_image) pending;
          while not(Queue.is_empty pending) do
            tick ();
            let source,image=Queue.take pending in
            append image;
            List.iter (fun (shared,rename)->
              let dest=shared source in
              if Hashtbl.mem present dest && not(Hashtbl.mem seen dest) then begin
                Hashtbl.add seen dest ();
                incr reused_slices;
                let transported=Int_map.fold (fun label suffix result->
                  Int_map.add (shared label) (rename suffix) result
                ) image Int_map.empty in
                Queue.push (dest,transported) pending
              end
            ) renamings
          done
        end
      ) root.edges
    );
    intern 0 (Int_map.bindings !output) in
  let local_actions=Array.map (List.filter (fun (shared,r)->shared.delta=[] && r.changes)) actions in
  let shared_actions=Array.map (List.filter (fun (shared,_)->shared.delta<>[])) actions in
  (* Index distinct interface guards by one required nonzero slot. At a
     fixed marking, actions with the same delta have the same destination,
     so their local relations can be grouped before evaluating any slice. *)
  let action_guards=Hashtbl.create 128 in
  let index_actions level row=
    List.iter(fun (shared,r)->
      check ();
      if shared.delta<>[] || (level<>0 && r.changes) then begin
        let previous=Option.value ~default:[] (Hashtbl.find_opt action_guards shared.guard) in
        Hashtbl.replace action_guards shared.guard ((level,shared.delta,r)::previous)
      end)row in
  index_actions 0 shared_actions.(0);
  Array.iter(fun class_->index_actions class_.first actions.(class_.first))plan.classes;
  let guards=Hashtbl.to_seq action_guards |> List.of_seq |> List.sort compare |> Array.of_list in
  let guard_slots=Array.make plan.widths.(0) [] and unguarded=ref [] in
  Array.iteri(fun id (guard,_)->match guard with
    | []->unguarded:=id::!unguarded
    | (slot,needed)::_ ->guard_slots.(slot)<-(needed,id)::guard_slots.(slot))guards;
  let classes_by_level=Array.make last None in
  Array.iter(fun class_->classes_by_level.(class_.first)<-Some class_)plan.classes;
  let action_profiles=Hashtbl.create 32 and action_profiles_built=ref 0 and action_profiles_reused=ref 0 in
  let image_actions ~local_steps marking =
    let active=List.fold_left(fun active (slot,tokens)->
      List.fold_left(fun active (needed,id)->
        tick ();
        let guard,_=guards.(id) in
        if Z.geq tokens needed && enabled {guard;delta=[]} marking then id::active else active
      )active guard_slots.(slot)) !unguarded marking |> List.sort Int.compare in
    let key=local_steps,active in
    match Hashtbl.find_opt action_profiles key with
    | Some profile->incr action_profiles_reused;profile
    | None->
      if Hashtbl.length action_profiles>=128 then Hashtbl.reset action_profiles;
      incr action_profiles_built;
      let grouped=Hashtbl.create 32 in
      List.iter(fun id->
        List.iter(fun (level,delta,r)->
          tick ();
          if local_steps || delta<>[] then begin
            let key=level,delta in
            let previous=Option.value ~default:[] (Hashtbl.find_opt grouped key) in
            Hashtbl.replace grouped key (r::previous)
          end)(snd guards.(id)))active;
      let profile=Hashtbl.to_seq grouped |> List.of_seq |> List.sort(fun (a,_) (b,_)->compare a b)
        |> List.map(fun ((level,delta),rs)->
          let class_=classes_by_level.(level) in
          let r=match class_,rs with
            | None,r::_ | Some _,[r]->r
            | _->List.concat_map (fun r->r.effects) rs |> List.sort_uniq compare |> relation in
          class_,delta,r) in
      Hashtbl.add action_profiles key profile;
      profile in
  let closure_costs=Array.init last (fun _->{searches=0;markings=0;elapsed=0.}) in
  let active_closure=ref None in
  let closure_profile () =
    let active=Option.map(fun (level,started)->level,Unix.gettimeofday()-.started) !active_closure in
    Array.to_list (Array.mapi(fun level cost->level,cost)closure_costs)
    |> List.filter(fun (_,cost)->cost.searches>0)
    |> List.sort(fun (_,a) (_,b)->Int.compare b.markings a.markings)
    |> List.filteri(fun i (level,_)->i<8 || Option.fold ~none:false ~some:(fun (p,_)->p=level)active)
    |> List.map(fun (level,cost)->
      let running=match active with Some(p,seconds) when p=level->seconds | _->0. in
      `Assoc["block",`Int level;"places",`Int plan.widths.(level);
        "searches",`Int cost.searches;"markings_examined",`Int cost.markings;
        "seconds",`Float(cost.elapsed+.running)]) in
  let local_closures=Hashtbl.create 16 in
  let closure relations =
    let key=List.map (fun r->r.index) relations |> List.sort_uniq Int.compare in
    memo local_closures key (fun ()->
      let cache=Hashtbl.create 128 in
      fun level source->
        if relations=[] then [source] else
          memo cache source (fun ()->
            let seen=Hashtbl.create 16 and pending=Queue.create () in
            let push target=
              if not(Hashtbl.mem seen target) then begin
                Hashtbl.add seen target ();
                Queue.add target pending
              end in
            let cost=closure_costs.(level) and started=Unix.gettimeofday() in
            cost.searches<-cost.searches+1;
            active_closure:=Some(level,started);
            Fun.protect ~finally:(fun ()->
              cost.elapsed<-cost.elapsed+.Unix.gettimeofday()-.started;
              active_closure:=None) (fun ()->
              push source;
              while not(Queue.is_empty pending) do
                tick ();
                let current=Queue.take pending in
                cost.markings<-cost.markings+1;
                List.iter (fun r->List.iter push (targets r current)) relations
              done;
              Hashtbl.to_seq_keys seen |> List.of_seq |> List.sort Int.compare))) in
  let profiles=Hashtbl.create 16 and shared_profiles=Hashtbl.create 128 in
  let saturate frontier =
    if frontier.id=0 then empty else
      let cache=Hashtbl.create 1024 in
      let profile shared = memo shared_profiles shared (fun ()->
        let marking=get shared in
        let rows=Array.map (fun class_->
          List.filter_map (fun (guard,r)->if enabled guard marking then Some r else None)
            local_actions.(class_.first)
        ) plan.classes in
        let key=Array.map (List.map (fun r->r.index)) rows |> Array.to_list in
        memo profiles key (fun ()->
          let per_level=Array.make last None in
          Array.iteri (fun i class_->
            if rows.(i)<>[] then
              Array.fill per_level class_.first (class_.after-class_.first) (Some (closure rows.(i)))
          ) plan.classes;
          Hashtbl.length profiles,per_level)) in
      let expand (profile_id,per_level) suffix =
        let copies_cache=Hashtbl.create 128 in
        let rec copies after labels count tail =
          if count=0 then tail else
            match labels with
            | [label]->insert_edge after label count tail
            | _ ->
              temporary copies_cache (after,labels,count,tail.id) (fun ()->
                let tail=copies after labels (count-1) tail in
                List.fold_left (fun result label->union result (insert_edge after label 1 tail))
                  empty labels) in
        let rec visit node =
          if node.id=1 then terminal else
            temporary cache (profile_id,node.id) (fun ()->
              match per_level.(node.level) with
              | None -> intern node.level (List.map (fun (label,child)->label,visit child) node.edges)
              | Some local->
                List.fold_left (fun result (label,child)->
                  let label,count=unpack node.level label in
                  let tail=visit child in
                  union result (copies ends.(node.level) (local node.level label) count tail)
                ) empty node.edges) in
        visit suffix in
      (* At fixed interface, independently close each local value of each
         reachable tuple. The DAG preserves the union of those tuples. *)
      by_interface frontier (fun shared suffix->
        Int_map.singleton shared (expand (profile shared) suffix)) in
  let image ~local_steps ~reached frontier =
    let move_cache=Hashtbl.create 1024 and change_cache=Hashtbl.create 1024 in
    let move class_ r suffix =
      let insert=insert class_.after in
      let rec change_histogram node =
        if node.level=class_.after then empty
        else temporary change_cache (class_.after,r.index,-1,node.id) (fun ()->
          List.fold_left (fun result (key,child)->
            let label,count=unpack node.level key in
            let later=insert_count class_.after label count (change_histogram child) in
            let result=union result later in
            match targets r label with
            | []->result
            | targets->
              let remaining=if count=1 then child
                else intern (node.level+1) [encode label (count-1),child] in
              List.fold_left (fun result target->
                union result (insert_count class_.after target 1 remaining)
              ) result targets
          ) empty node.edges) in
      let rec change previous node =
        if node.level=class_.after then empty
        else temporary change_cache (class_.after,r.index,previous,node.id) (fun ()->
          List.fold_left (fun result (label,child)->
            let result=union result (insert label (change label child)) in
            if label=previous then result else
              (* Firing from one copy of this local value covers the whole run. *)
              List.fold_left (fun result target->union result (insert target child))
                result (targets r label)
          ) empty node.edges) in
      let rec visit node = temporary move_cache (class_.first,r.index,node.id) (fun ()->
        if node.level=class_.first then
          if histogram.(node.level) then change_histogram node else change (-1) node
        else
          List.filter_map (fun (label,child)->
            let next=visit child in if next.id=0 then None else Some (label,next)
          ) node.edges |> intern node.level
      ) in
      visit suffix in
    by_interface ~reached frontier (fun shared_id suffix->
      let output=ref Int_map.empty in
      let emit label branch = output:=add label branch !output in
      let marking=get shared_id in
      (* The source slice is closed under swaps of resources with equal
         interface columns. All destinations in such an orbit give the
         same normalized image after closing the destination stabilizer. *)
      let tied=List.concat_map (fun family->
        let columns=column_values marking family and slots=family.columns.(0) in
        List.init (Array.length columns-1) Fun.id |> List.filter_map (fun i->
          if columns.(i)=columns.(i+1) then Some (slots.(i),slots.(i+1)) else None)
      ) plan.resources in
      let choices=Hashtbl.create 16 in
      let representative dest =
        if dest=shared_id || tied=[] then true else
          let keep=memo choices dest (fun ()->
            let target=get dest in
            let rec ordered a b i =
              if i=Array.length a then true else
              let cmp=Z.compare (Petri.Arcs.weight a.(i) target) (Petri.Arcs.weight b.(i) target) in
              if cmp=0 then ordered a b (i+1) else cmp<0 in
            List.for_all (fun (a,b)->ordered a b 0) tied) in
          if not keep then incr skipped_outputs;
          keep in
      List.iter(fun (class_,delta,r)->
        tick ();
        let destination=value (update marking delta) in
        if representative destination then
          let branch=match class_ with None->suffix | Some class_->move class_ r suffix in
          emit destination branch
      )(image_actions ~local_steps marking);
      !output) in
  (* Collapse runs in the source tuple DAG without enumerating its paths.
     Temporary tails remain in the source encoding until recursively copied. *)
  let convert_class class_ source_epoch =
    let cache=Hashtbl.create 128 in
    let to_histogram=histogram.(class_.first) in
    let rec visit node =
      if node.id<=1 then node else memo cache node.id (fun ()->
        let level=node.level in
        if level<class_.first || level>=class_.after then
          intern level (List.map (fun (key,child)->key,visit child) node.edges)
        else if to_histogram then begin
            let rec runs label count tail =
              if tail.level=class_.after then [encode label count,visit tail]
              else match tail.edges with
                | (head,child)::rest when head=label ->
                  let longer=runs label (count+1) child in
                  if rest=[] then longer else
                    (encode label count,visit (intern_at source_epoch tail.level rest))::longer
                | _ -> [encode label count,visit tail] in
            intern level (List.concat_map (fun (label,child)->runs label 1 child) node.edges)
        end else begin
          (* Histograms that differ only by a multiplicity can share the
             first tuple edge. Merge their suffixes once at that edge. *)
          List.fold_left (fun edges (key,child)->
            let label=key/radix and count=key mod radix in
            let tail=ref (visit child) in
            for position=level+count-1 downto level+1 do
              tail:=intern position [label,!tail]
            done;
            add label !tail edges
          ) Int_map.empty node.edges |> Int_map.bindings |> intern level
        end) in
    visit in
  let started=ref 0 and phase=ref "" and fallback=ref None and trials=ref [] in
  let histogram_classes () =
    Array.to_list plan.classes |> List.filter_map (fun c->
      if histogram.(c.first) then Some (c.after-c.first) else None) in
  let checkpoint ?(sample_peak=false) frontier name =
    phase:=name;
    let markings=List.length frontier.edges and last_sample=ref 0. in
    let report ()=
      let now=Unix.gettimeofday () in
      if now-. !last_sample>=10. then begin
        last_sample:=now;
        progress {round= !started;phase= !phase;peak_interned_nodes= !peak;nodes_allocated= !next_id-2;
          frontier_interface_markings=markings;interned_values=Dynarray.length values;
          reused_interface_slices= !reused_slices;canonicalized_interface_outputs= !canonicalized_outputs;
          skipped_symmetric_outputs= !skipped_outputs;
          saturation_fallback= !fallback;histogram_classes=histogram_classes ();
          encoding_trials=List.rev !trials;local_closures=closure_profile ();
          action_profiles_built= !action_profiles_built;action_profiles_reused= !action_profiles_reused}
      end in
    if sample_peak then peak:=max !peak (Nodes.count nodes);
    heartbeat:=report;
    report () in
  let forget_temporary () =
    Hashtbl.clear union_cache;
    Hashtbl.clear diff_cache;
    Hashtbl.clear insertion_cache;
    Hashtbl.clear histogram_insertions;
    Hashtbl.clear renamed_nodes in
  let bounded ~nodes ~work ~deadline run =
    expansion_limit:=Some (!next_id+nodes,!operations+work,deadline);
    Fun.protect ~finally:(fun ()->expansion_limit:=None) run in
  let saturated ?(deadline=infinity) run =
    let budget=max 0 (min saturation_budget (max 1 (memory / 1024))) in
    bounded ~nodes:budget ~work:(8*budget) ~deadline run in
  let probes=if encoding<>Auto then [] else
    Array.to_list plan.classes |> List.filter (fun c->c.after-c.first>=8)
    |> List.sort (fun a b->Int.compare (b.after-b.first) (a.after-a.first))
    |> List.filteri (fun i _->i<4)
    |> List.map (fun class_->{class_;last_sample=None;samples=0}) in
  let previous_step=ref None in
  let probe_due probe =
    probe.samples<5 && !started>=probe_round &&
    match probe.last_sample with
    | None->true
    | Some (round,baseline)->
      let age= !started-round in
      age>=16 ||
      (age>=4 && Option.fold ~none:false ~some:(fun step->
        step.bytes>=max 1_000_000. (8.*.baseline.bytes) ||
        step.nodes>=max 5_000 (8*baseline.nodes)
      ) !previous_step) in
  let measure ?(renames=false) run =
    let before=Unix.gettimeofday () and nodes= !next_id and work= !operations
    and bytes=Gc.allocated_bytes () and renamed= !rename_seconds in
    measure_renames:=renames;
    let result=Fun.protect ~finally:(fun ()->measure_renames:=false) run in
    result,{seconds=Unix.gettimeofday ()-.before;nodes= !next_id-nodes;work= !operations-work;
      bytes=Gc.allocated_bytes ()-.bytes;renaming= !rename_seconds-.renamed} in
  let sample_json (sample:image_sample)=`Assoc [
    "seconds",`Float sample.seconds;"nodes_allocated",`Int sample.nodes;
    "bytes_allocated",`Float sample.bytes;"renaming_seconds",`Float sample.renaming] in
  let better ~baseline ~candidate =
    if max baseline.seconds candidate.seconds<0.05 then
      (* Sub-50ms trials are sensitive to GC and scheduling jitter. *)
      candidate.bytes<=0.9*.baseline.bytes && candidate.nodes<=baseline.nodes*3/2+1
    else
      (candidate.seconds<=0.9*.baseline.seconds && candidate.bytes<=1.15*.baseline.bytes) ||
      (candidate.seconds<=1.1*.baseline.seconds && candidate.bytes<=0.8*.baseline.bytes) in
  let encoding_name histogram=if histogram then "histogram" else "tuple" in
  let counters ()= !reused_slices,!canonicalized_outputs,!skipped_outputs in
  let restore_counters (reused,canonicalized,skipped) =
    reused_slices:=reused;canonicalized_outputs:=canonicalized;skipped_outputs:=skipped in
  let rec close ~local_steps reached frontier =
    check ();
    incr started;
    let step ?(report=true) reached frontier =
      if report then
        checkpoint ~sample_peak:(!started<=4 || !started mod 8=0) frontier
          (if local_steps then "single_step_image" else "saturated_image");
      let entries=diff (image ~local_steps ~reached frontier) reached in
      let next=if local_steps || entries.id=0 then entries else begin
        if report then checkpoint entries "local_closure";
        diff (saturate entries) reached
      end in
      union reached next,next in
    let run step=if local_steps then step () else saturated step in
    let (reached,next),sample=match List.find_opt probe_due probes with
      | Some probe->
        let class_=probe.class_ in
        let source_histogram=histogram.(class_.first) in
        checkpoint ~sample_peak:true frontier "encoding_probe";
        let original_counters=counters () in
        let ((_,next),baseline) as original=run (fun ()->
          measure ~renames:true (fun ()->step ~report:false reached frontier)) in
        if next.id=0 then original else begin
          probe.samples<-probe.samples+1;
          let baseline_counters=counters () and source_epoch= !generation in
          restore_counters original_counters;
          forget_temporary ();
          incr next_generation;
          generation:= !next_generation;
          set_histogram class_ (not source_histogram);
          let conversion_seconds=ref 0. in
          let limited=ref None in
          let trial=
            try
              let begin_probe=Unix.gettimeofday () in
              Some (bounded
                ~nodes:(min 1_500_000 (max 20_000 (4*baseline.nodes)))
                ~work:(min 12_000_000 (max 160_000 (4*baseline.work)))
                ~deadline:(begin_probe+.min 20. (max 1. (3.*.baseline.seconds)))
                (fun ()->
                  let convert=convert_class class_ source_epoch in
                  let reached,frontier=Fun.protect
                    ~finally:(fun ()->conversion_seconds:=Unix.gettimeofday ()-.begin_probe)
                    (fun ()->convert reached,convert frontier) in
                  measure ~renames:true (fun ()->step ~report:false reached frontier)))
            with
            | Saturation_budget->limited:=Some "probe_budget";None
            | Status.Error(Status.Out_of_memory,_)->limited:=Some "probe_memory";None in
          let switch=match trial with
            | None->false
            | Some(_,candidate)->better ~baseline ~candidate in
          let candidate=match trial with None->`Null | Some(_,stats)->sample_json stats in
          trials:=`Assoc["round",`Int !started;"class_size",`Int(class_.after-class_.first);
            "class_start",`Int class_.first;
            "baseline",`String(encoding_name source_histogram);
            "selected",`String(encoding_name (source_histogram<>switch));
            "tuple",(if source_histogram then candidate else sample_json baseline);
            "histogram",(if source_histogram then sample_json baseline else candidate);
            "reason",(match !limited with Some reason->`String reason
                      | None->`String (if switch then "better_image" else "keep_baseline"));
            "conversion_seconds",`Float !conversion_seconds]::!trials;
          forget_temporary ();
          let chosen=if switch then Option.get trial else begin
            generation:=source_epoch;
            set_histogram class_ source_histogram;
            restore_counters baseline_counters;
            if !limited=Some "probe_memory" then Gc.full_major ();
            original
          end in
          probe.last_sample<-Some(!started,snd chosen);
          chosen
        end
      | None when probes<>[]->run (fun ()->measure (fun ()->step reached frontier))
      | None->run (fun ()->step reached frontier),{seconds=0.;nodes=0;work=0;bytes=0.;renaming=0.} in
    previous_step:=Some sample;
    forget_temporary ();
    if next.id=0 then reached else close ~local_steps reached next in
  let reached=
    if Array.for_all ((=) []) shared_actions then begin
      checkpoint ~sample_peak:true initial "local_closure";
      started:=1;
      saturate initial
    end else
      try
        checkpoint ~sample_peak:true initial "initial_local_closure";
        let seed=saturated ~deadline:(Unix.gettimeofday()+.60.) (fun ()->saturate initial) in
        close ~local_steps:false seed seed
      with Saturation_budget->
        (* The speculative traversal may have materialized a very broad
           frontier. Restart from the small seed without local expansion. *)
        fallback:=Some !phase;
        started:=0;
        previous_step:=None;
        List.iter (fun probe->probe.last_sample<-None) probes;
        forget_temporary ();
        Gc.full_major ();
        let initial=if !generation=initial.encoding then initial else initial_diagram () in
        close ~local_steps:true initial initial in
  forget_temporary ();
  let binomials=Hashtbl.create 128 in
  checkpoint reached "weighted_count";
  let choose n k =
    if k=0 || k=n then Z.one else
      memo binomials (n,k) (fun ()->
        let result=ref Z.one in
        for i=1 to min k (n-k) do
          result:=Z.divexact (Z.mul !result (Z.of_int (n-i+1))) (Z.of_int i)
        done;
        !result) in
  (* At a change of value, choose which remaining labelled residents had
     the preceding value. The product of these choices is the orbit size. *)
  let counter accepts =
    let counts=Hashtbl.create 128 in
    let rec count previous run node =
      if node.id=0 then Z.zero else if node.id=1 then Z.one
      else memo counts (node.id,previous,run) (fun ()->
        let after=ends.(node.level) in
        List.fold_left (fun n (key,child)->
          let label,multiplicity=unpack node.level key in
          if not(accepts node.level label) then n else
            let coefficient,run=
              if histogram.(node.level) then choose (after-node.level) multiplicity,0
              else if label=previous then Z.one,run+1
              else choose (after-node.level+run) run,1 in
            let tail=if child.level=after then count (-1) 0 child else count label run child in
            Z.add n (Z.mul coefficient tail)
        ) Z.zero node.edges) in
    count (-1) 0 in
  let count_states=counter (fun _ _->true) in
  let deadlock_counters=Hashtbl.create 16 in
  let count_deadlocks label suffix =
    let marking=get label in
    let active row=List.filter_map (fun (firing,r)->if enabled firing marking then Some r else None) row in
    if active actions.(0)<>[] then Z.zero else
      let rows=Array.map (fun c->active actions.(c.first)) plan.classes in
      let key=Array.map (List.map (fun r->r.index)) rows |> Array.to_list in
      let count=memo deadlock_counters key (fun ()->
        let accepts=Array.make last (fun _->true) in
        Array.iteri (fun i class_->
          let cache=Hashtbl.create 64 in
          let inactive local=memo cache local (fun ()->
            let marking=get local in
            not (List.exists (fun relation->
              relation.unguarded<>[] || List.exists (fun (slot,_) ->
                match Int_map.find_opt slot relation.at_slot with
                | None->false
                | Some firings->List.exists (fun firing->enabled firing marking) firings
              ) marking
            ) rows.(i))) in
          Array.fill accepts class_.first (class_.after-class_.first) inactive
        ) plan.classes;
        counter (fun level local->accepts.(level) local)) in
      count suffix in
  let states,deadlocks=List.fold_left (fun (states,deadlocks) (label,suffix)->
    let weight=interface_weight label in
    Z.add states (Z.mul weight (count_states suffix)),
    Z.add deadlocks (Z.mul weight (count_deadlocks label suffix))
  ) (Z.zero,Z.zero) reached.edges in
  check ();
  (* Count physical DAG nodes separately from the weighted counting cache. *)
  let visited=Hashtbl.create 128 in
  let rec visit node =
    if node.id>1 && not(Hashtbl.mem visited node.id) then begin
      tick ();
      Hashtbl.add visited node.id ();
      List.iter (fun (_,child)->visit child) node.edges
    end in
  visit reached;
  {states;deadlocks;rounds= !started;nodes=Hashtbl.length visited;
   peak_interned_nodes=max !peak (Nodes.count nodes);reused_interface_slices= !reused_slices;
   canonicalized_interface_outputs= !canonicalized_outputs;skipped_symmetric_outputs= !skipped_outputs;
   saturation_fallback= !fallback;histogram_classes=histogram_classes ();encoding_trials=List.rev !trials;
   local_closures=closure_profile ();
   action_profiles_built= !action_profiles_built;action_profiles_reused= !action_profiles_reused}
