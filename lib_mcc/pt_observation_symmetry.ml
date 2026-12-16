(* Names propose permutations. Only the initial marking and the complete
   weighted incidence certify them. The caller selects generators preserving
   the observations of each property. *)
type permutation = { places : int array; events : int array }

let detect ~check (net:Petri.t) =
  let names=Array.map(fun (place:Petri.place)->place.id)net.places in
  let shape name =
    let words,coordinates=String.split_on_char '_' name |> List.fold_left(fun (words,coords) part->
      match int_of_string_opt part with
      | Some n->None::words,n::coords
      | None->Some part::words,coords)([],[]) in
    List.rev words,Array.of_list(List.rev coordinates) in
  let places=Array.map shape names in
  let labels=Hashtbl.create (Array.length places) and axes=Hashtbl.create 32 in
  Array.iteri(fun p ((words,coords) as name)->
    Hashtbl.replace labels name p;
    Array.iteri(fun i n->
      let key=words,i in
      let old=Option.value ~default:[] (Hashtbl.find_opt axes key) in
      Hashtbl.replace axes key (n::old))coords)places;
  if Hashtbl.length labels<>Array.length places then [] else
  let domains=Hashtbl.to_seq_values axes |> Seq.map (List.sort_uniq Int.compare)
    |> List.of_seq |> List.filter(fun xs->List.length xs>1 && List.length xs<=32)
    |> List.sort_uniq compare in
  if domains=[] then [] else
  let incidence=Hashtbl.create (Array.length net.transitions) in
  Array.iteri(fun i (event:Petri.transition)->
    let key=event.pre,event.post in
    Hashtbl.replace incidence key (i::Option.value ~default:[] (Hashtbl.find_opt incidence key)))net.transitions;
  let initial=Petri.initial net in
  let propose domain a b =
    let exception Rejected in
    try
      let permutation=Array.mapi(fun p (words,coords)->
        check();
        let next=Array.mapi(fun i n->
          if List.sort_uniq Int.compare (Hashtbl.find axes (words,i))<>domain then n
          else if n=a then b else if n=b then a else n)coords in
        let q=match Hashtbl.find_opt labels (words,next) with Some q->q | None->raise Rejected in
        if not(Z.equal initial.(p) initial.(q)) then raise Rejected;
        q)places in
      if not(Array.exists Fun.id (Array.mapi (<>) permutation)) then raise Rejected;
      let event_map=Array.make (Array.length net.transitions) (-1) in
      let rename arcs=List.map(fun (p,w)->permutation.(p),w)arcs |> List.sort compare in
      Hashtbl.iter(fun (pre,post) events->
        check();
        let peers=match Hashtbl.find_opt incidence (rename pre,rename post) with
          | Some peers when List.length peers=List.length events->peers
          | _->raise Rejected in
        List.iter2(fun i j->event_map.(i)<-j)events peers)incidence;
      Some {places=permutation;events=event_map}
    with Rejected->None in
  let pairs domain =
    let rec loop = function []->[] | a::rest->List.map(fun b->a,b)rest @ loop rest in
    loop domain in
  List.concat_map(fun domain->
    List.filter_map(fun (a,b)->propose domain a b)(pairs domain))domains

let preserving ~check (net:Petri.t) atoms generators =
  let places=Hashtbl.create (Array.length net.places) and events=Hashtbl.create (Array.length net.transitions) in
  Array.iteri(fun i (p:Petri.place)->Hashtbl.add places p.id i)net.places;
  Array.iteri(fun i (t:Petri.transition)->Hashtbl.add events t.id i)net.transitions;
  let rec terms acc = function
    | Property.Tokens ids->List.map (Hashtbl.find places)ids::acc
    | Sum xs | Product xs->List.fold_left terms acc xs
    | Difference(a,b)->terms (terms acc a) b
    | Constant _->acc in
  let token_sets=List.fold_left(fun acc->function Property.Le(a,b)->terms (terms acc a)b | _->acc)[]atoms in
  let event_sets=List.filter_map(function Property.Fireable ids->Some(List.map (Hashtbl.find events)ids) | _->None)atoms in
  let fixes permutation xs =
    List.sort Int.compare xs=List.sort Int.compare(List.map (Array.get permutation)xs) in
  List.filter(fun generator->
    check();
    List.for_all(fixes generator.places)token_sets &&
    List.for_all(fixes generator.events)event_sets)generators

let normalize ~check generators =
  let moves=List.map(fun g->
    Array.mapi(fun p q->p,q)g.places |> Array.to_list |> List.filter(fun(p,q)->p<>q))generators in
  fun marking->
    let current=Array.copy marking in
    let rec lower steps =
      check();
      if steps>0 then
        match List.find_opt(fun swaps->
          List.find_map(fun (p,q)->let order=Z.compare current.(q) current.(p) in
            if order=0 then None else Some(order<0))swaps=Some true)moves with
        | None->()
        | Some swaps->
          List.map(fun (p,q)->p,current.(q))swaps |> List.iter(fun (p,n)->current.(p)<-n);
          lower(steps-1) in
    (* Every selected permutation is certified. Stopping before reaching a
       canonical representative can duplicate an orbit, but cannot merge
       two inequivalent states or change any observed path. *)
    lower 96;
    current

let graph ~check ~limit (net:Petri.t) generators =
  let normalize=normalize ~check generators in
  let module States=Hashtbl.Make(struct
    type t=Z.t array
    let equal a b=Array.for_all2 Z.equal a b
    let hash a=Hashtbl.hash_param (Array.length a+1) (2*Array.length a+1) a
  end) in
  let seen=States.create 256 and todo=Queue.create () in
  let markings=Array.make limit [||] and edges=Array.make limit [] in
  let edge_count=ref 0 in
  let generators=List.map(fun g->
    let pairs=Array.mapi(fun p q->p,q)g.places |> Array.to_list
      |> List.filter(fun (p,q)->p<>q) in
    pairs,g.events)generators in
  let representatives marking =
    let parents=Array.init (Array.length net.transitions) Fun.id in
    let rec root i=
      let p=parents.(i) in
      if p=i then i else begin let r=root p in parents.(i)<-r;r end in
    List.iter(fun (pairs,permutation)->
      if List.for_all(fun (p,q)->Z.equal marking.(p) marking.(q))pairs then
        Array.iteri(fun i j->
          let a=root i and b=root j in
          parents.(max a b)<-min a b)permutation)generators;
    root in
  let add marking =
    let canonical=normalize marking in
    match States.find_opt seen canonical with
    | Some i->i
    | None->
      let i=States.length seen in
      if i>=limit then raise Early_proofs.Budget;
      markings.(i)<-canonical;
      States.add seen canonical i;Queue.add i todo;i in
  ignore(add(Petri.initial net));
  while not(Queue.is_empty todo) do
    check();
    let i=Queue.take todo in
    let marking=markings.(i) in
    let representative=representatives marking in
    let next=ref [] in
    Array.iteri(fun j tr->
      check();
      if j=representative j && Petri.enabled tr marking then
        next:=add(Petri.fire tr marking)::!next)net.transitions;
    let next=List.sort_uniq Int.compare !next in
    edge_count:= !edge_count+List.length next;
    if !edge_count>limit*24 then raise Early_proofs.Budget;
    edges.(i)<-next
  done;
  let count=States.length seen in
  Array.sub markings 0 count,Array.sub edges 0 count

let prove_ctl ~check ~deadline (net:Petri.t) queries publish =
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Early_proofs.Budget in
  let rec atoms acc = function
    | (Property.Fireable _ | Le _) as atom->atom::acc
    | Neg f | EX f | AX f | EF f | AF f | EG f | AG f->atoms acc f
    | And fs | Or fs->List.fold_left atoms acc fs
    | EU(a,b) | AU(a,b)->atoms (atoms acc a) b
    | True | False | Deadlock->acc in
  if Array.length net.places<=512 && Array.length net.transitions<=1024 then begin
    let generators=detect ~check net in
    if generators<>[] then begin
      let concrete=Property.concrete_predicate ~check net in
      let groups=Hashtbl.create 16 and order=ref [] in
      List.iter(fun (p:Property.t)->
        let group=preserving ~check net (atoms [] p.formula) generators in
        if group<>[] then begin
          let previous=match Hashtbl.find_opt groups group with
            | Some pending->pending
            | None->order:=group::!order;[] in
          Hashtbl.replace groups group (p::previous)
        end)queries;
      let order=List.rev !order in
      let count=List.length order in
      List.iteri(fun i group->
        let now=Unix.gettimeofday() in
        let until=now+.min 2. (max 0. (deadline-.now)/.float_of_int(count-i)) in
        let check_local ()=check();if Unix.gettimeofday()>=until then raise Early_proofs.Budget in
        try
          let markings,edges=graph ~check:check_local ~limit:4096 net group in
          let offsets=Array.make (Array.length edges+1) 0 in
          Array.iteri(fun i row->offsets.(i+1)<-offsets.(i)+List.length row)edges;
          let targets=Array.to_list edges |> List.concat |> Array.of_list in
          let evaluate=Explicit_ctl.make_csr ~check:check_local offsets targets
            ~atom:(fun i formula->concrete formula markings.(i)) in
          List.iter(fun (p:Property.t)->publish p.id (evaluate p.formula).(0) (Array.length markings))
            (List.rev (Hashtbl.find groups group))
        with Early_proofs.Budget->())order
    end
  end
