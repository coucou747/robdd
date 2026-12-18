type family = { members : int array array; local : bool }

(* An edge records its direction and weight at both ends. Initial markings
   and property observations color the place vertices before refinement. *)
type graph = {
  net : Petri.t;
  observed : bool array;
  transition_labels : int array;
  edges : (bool * Z.t * int) list array;
  colors : int array;
}

let intern table key =
  match Hashtbl.find_opt table key with
  | Some color -> color
  | None ->
    let color=Hashtbl.length table in
    Hashtbl.add table key color;
    color

let graph ~check ?(refine_colors=true) ?transition_labels ~observed (net:Petri.t) =
  let places=Array.length net.places in
  let size=places+Array.length net.transitions in
  let edges=Array.make size [] in
  Array.iteri(fun t (tr:Petri.transition)->
    check();
    let vertex=places+t in
    let add input (p,weight) =
      edges.(p)<-(input,weight,vertex)::edges.(p);
      edges.(vertex)<-(input,weight,p)::edges.(vertex) in
    List.iter (add true) tr.pre;
    List.iter (add false) tr.post
  )net.transitions;
  let initial=Hashtbl.create 16 in
  let labels=Option.value ~default:(Array.make(Array.length net.transitions) "") transition_labels in
  if Array.length labels<>Array.length net.transitions then invalid_arg "Symmetry.graph: transition label length mismatch";
  let label_ids=Hashtbl.create 16 in
  let transition_labels=Array.map(fun label->intern label_ids label)labels in
  let colors=Array.init size (fun i->
    if i>=places then intern initial (`Transition transition_labels.(i-places))
    else intern initial (`Place(net.places.(i).initial,if observed.(i) then i else -1))) in
  let rec refine rounds previous colors =
    if rounds=0 then colors else
    let keys=Hashtbl.create previous in
    let refined=Array.mapi(fun i adjacent->
      check();
      let signature=List.map(fun (dir,w,j)->dir,w,colors.(j))adjacent |> List.sort compare in
      intern keys (colors.(i),signature)
    )edges in
    let count=Hashtbl.length keys in
    if count=previous then refined else refine (rounds-1) count refined in
  let colors=if refine_colors then refine 6 (Hashtbl.length initial) colors else colors in
  {net;observed;transition_labels;edges;colors}

let incidence map (tr:Petri.transition) =
  let arcs xs=List.map(fun (p,w)->map p,w)xs |> List.sort compare in
  arcs tr.pre,arcs tr.post

(* After removing fixed places, a transition can touch at most one component.
   Matching normalized incidence multisets (including the fixed endpoints)
   proves every component exchange, including parallel transitions. *)
let local_families ~check g =
  let places=Array.length g.net.places in
  let counts=Array.make (Array.length g.colors) 0 in
  Array.iter(fun c->counts.(c)<-counts.(c)+1)g.colors;
  let seen=Array.mapi(fun i c->g.observed.(i) || counts.(c)=1)(Array.sub g.colors 0 places) in
  let seen_transitions=Array.make (Array.length g.net.transitions) false in
  let candidates=Hashtbl.create 16 in
  for seed=0 to places-1 do
    check();
    if not seen.(seed) then begin
      let pending=Queue.create() and members=ref [] and transitions=ref [] in
      let visit p=if not seen.(p) then begin seen.(p)<-true;Queue.push p pending end in
      visit seed;
      while not(Queue.is_empty pending) do
        check();
        let p=Queue.pop pending in
        members:=p::!members;
        List.iter(fun (_,_,vertex)->
          let t=vertex-places in
          if not seen_transitions.(t) then begin
            seen_transitions.(t)<-true;
            transitions:=t::!transitions;
            List.iter(fun (_,_,neighbor)->visit neighbor)g.edges.(vertex)
          end)g.edges.(p)
      done;
      let members=Array.of_list !members in
      Array.sort(fun a b->compare (g.colors.(a),a) (g.colors.(b),b))members;
      let signature=Array.to_list(Array.map(fun p->g.colors.(p))members),List.length !transitions in
      let copies=Option.value ~default:[](Hashtbl.find_opt candidates signature) in
      Hashtbl.replace candidates signature ((members,!transitions)::copies)
    end
  done;
  let roles=Array.make places (-1) and buckets=Hashtbl.create 16 in
  Hashtbl.iter(fun (colors,_) components->
    if List.length components>1 then
      List.iter(fun (members,transitions)->
        Array.iteri(fun role p->roles.(p)<-role)members;
        let map p=if roles.(p)<0 then p else -1-roles.(p) in
        let signature=colors,
          List.map(fun t->check();incidence map g.net.transitions.(t)) transitions |> List.sort compare in
        Array.iter(fun p->roles.(p)<- -1)members;
        let copies=Option.value ~default:[](Hashtbl.find_opt buckets signature) in
        Hashtbl.replace buckets signature (members::copies)
      )components
  )candidates;
  Hashtbl.to_seq_values buckets |> Seq.filter_map(function
    | _::_::_ as members->Some {members=Array.of_list members;local=true}
    | _->None) |> List.of_seq
  |> List.sort(fun a b->compare a.members.(0) b.members.(0))

module Incidence_counts = Hashtbl.Make(struct
  type t = int * Petri.Arcs.arcs * Petri.Arcs.arcs
  let equal = (=)
  let hash (label,pre,post) =
    let add h (place,weight)=(h*65599+place)*31+Z.hash weight in
    List.fold_left add (List.fold_left add (17+label) pre * 37) post
end)

let incidence_counts ~check ?transition_labels (net:Petri.t) =
  let labels=Option.value ~default:(Array.make(Array.length net.transitions) 0) transition_labels in
  let table=Incidence_counts.create (Array.length net.transitions) in
  Array.iteri(fun i tr->
    check();
    let key=labels.(i),tr.Petri.pre,tr.post in
    let count=Option.value ~default:0(Incidence_counts.find_opt table key) in
    Incidence_counts.replace table key (count+1)
  )net.transitions;
  table

(* Checking affected transitions suffices: the place permutation induces a
   bijection on incidence signatures, including signatures absent in the net. *)
let verifies ~check g counts permutation =
  let n=Array.length g.net.places in
  let seen=Array.make n false in
  let valid p q =
    check();
    if q<0 || q>=n || seen.(q) || g.colors.(p)<>g.colors.(q)
       || (g.observed.(p) && p<>q) then false
    else begin seen.(q)<-true;true end in
  if Array.length permutation<>n || not(Seq.for_all (fun (p,q)->valid p q)
      (Array.to_seqi permutation)) then false
  else begin
    let affected=Hashtbl.create 16 in
    Array.iteri(fun p q->
      if p<>q then List.iter(fun (_,_,v)->Hashtbl.replace affected (v-n) ())g.edges.(p)
    )permutation;
    Seq.for_all(fun t->
      check();
      let tr=g.net.transitions.(t) in
      let pre,post=incidence (Array.get permutation) tr in
      Incidence_counts.find_opt counts (g.transition_labels.(t),tr.pre,tr.post)
      = Incidence_counts.find_opt counts (g.transition_labels.(t),pre,post)
    )(Hashtbl.to_seq_keys affected)
  end

(* Parameterized PNML exporters often expose process indices in identifiers.
   Use decimal columns only to propose generators for coupled processes.
   Neither matching names nor color refinement establishes an automorphism. *)
let identifier_parts id =
  let digit c=c>='0' && c<='9' in
  let n=String.length id in
  let rec scan start i literals numbers =
    if i=n then List.rev(String.sub id start (n-start)::literals),Array.of_list(List.rev numbers)
    else if not(digit id.[i]) then scan start (i+1) literals numbers
    else
      let j=ref(i+1) in
      while !j<n && digit id.[!j] do incr j done;
      scan !j !j (String.sub id start (i-start)::literals)
        (String.sub id i (!j-i)::numbers) in
  scan 0 0 [] []

let coupled_candidates ~check ?(all_axes=false) ?(with_cycles=false) ?on_family g =
  let net=g.net in
  let templates=Hashtbl.create 16 and place_ids=Hashtbl.create (Array.length net.places) in
  let parts=Array.mapi(fun p (place:Petri.place)->
    check();
    Hashtbl.add place_ids place.id p;
    let literals,numbers=identifier_parts place.id in
    let columns=match Hashtbl.find_opt templates literals with
      | Some columns->columns
      | None->
        let columns=Array.make (Array.length numbers) [] in
        Hashtbl.add templates literals columns;
        columns in
    Array.iteri(fun i value->columns.(i)<-value::columns.(i))numbers;
    literals,numbers
  )net.places in
  Hashtbl.iter(fun _ columns->Array.iteri(fun i labels->
    columns.(i)<-List.sort_uniq String.compare labels)columns)templates;
  let proposals=Hashtbl.to_seq_values templates |> Seq.flat_map Array.to_seq
    |> Seq.filter(fun xs->List.length xs>=2)
    |> List.of_seq
    |> List.sort_uniq (fun a b->compare (List.length b,a) (List.length a,b)) in
  let counts=lazy(incidence_counts ~check ~transition_labels:g.transition_labels net) in
  let proposal labels =
    let roles=Array.map(fun (literals,_)->Array.map ((=) labels)(Hashtbl.find templates literals))parts in
    let attempts=ref (2*List.length labels+16) in
    let permutation rename =
      let permute p (literals,values) =
        let renamed=Array.mapi(fun i value->
          if roles.(p).(i) then rename value else value)values in
        if renamed=values then p else
        let id=String.concat "" (List.concat_map (fun (literal,value)->[literal;value])
          (List.mapi(fun i literal->literal,if i<Array.length renamed then renamed.(i) else "")literals)) in
        Option.value ~default:(-1)(Hashtbl.find_opt place_ids id) in
      Array.mapi permute parts in
    let validated map=verifies ~check g (Lazy.force counts) map in
    let swap a b =
      decr attempts;
      validated (permutation (fun value->if value=a then b else if value=b then a else value)) in
    let by_label=Hashtbl.create (List.length labels) in
    Array.iteri(fun p (_,values)->
      let indices=Array.to_list(Array.mapi(fun i value->if roles.(p).(i) then Some value else None)values)
        |> List.filter_map Fun.id |> List.sort_uniq String.compare in
      match indices with
      | [label]->
        let places=Option.value ~default:[](Hashtbl.find_opt by_label label) in
        Hashtbl.replace by_label label (p::places)
      | _->())parts;
    let members label =
      Option.value ~default:[](Hashtbl.find_opt by_label label)
      |> List.sort(fun p q->compare (g.colors.(p),net.places.(p).id) (g.colors.(q),net.places.(q).id))
      |> Array.of_list in
    let rec partition = function
      | _ when !attempts<=0->[]
      | [] | [_]->[]
      | first::rest->
        let copies,others=List.partition(fun label->
          check();!attempts>0 && swap first label)rest in
        if copies<>[] then begin
          (* All star transpositions generate the full symmetric group. *)
          let labels=first::copies in
          let family={members=Array.of_list(List.map members labels);local=false} in
          Option.iter(fun publish->
            let swaps=List.map(fun other->permutation(fun value->
              if value=first then other else if value=other then first else value))copies in
            publish family swaps)on_family;
          let cycle=if not with_cycles then None else begin
            let successor=Hashtbl.create (List.length labels) in
            List.iter2 (Hashtbl.add successor) labels (copies@[first]);
            (* Every occurrence of a member coordinate is renamed, including
               places that involve more than one member of the family. *)
            let map=permutation (fun value->
              Option.value ~default:value (Hashtbl.find_opt successor value)) in
            if validated map then Some map else None
          end in
          (family,cycle)::partition others
        end else partition others in
    partition (List.filter(Hashtbl.mem by_label)labels) in
  let proposals=List.take 3 proposals in
  if all_axes then List.concat_map proposal proposals else
    List.find_map(fun labels->match proposal labels with []->None | families->Some families)
      proposals |> Option.value ~default:[]

let coupled_families ~check ?all_axes g =
  List.map fst (coupled_candidates ~check ?all_axes g)

let detect ~check ?transition_labels ~observed net =
  let g=graph ~check ?transition_labels ~observed net in
  match local_families ~check g with
  | []->coupled_families ~check g
  | families->families

(* Numeric process indices give cheap automorphism candidates. For callers
   whose full refinement graph exceeds its budget, validate those candidates
   directly against initial markings and transition incidence. *)
let detect_coupled ~check ?transition_labels ~observed net =
  let g=graph ~check ~refine_colors:false ?transition_labels ~observed net in
  coupled_families ~check g

let detect_coupled_cycles ~check ~observed net =
  let g=graph ~check ~refine_colors:false ~observed net in
  coupled_candidates ~check ~with_cycles:true g
  |> List.filter_map(fun (family,cycle)->
    Option.map(fun map->Array.length family.members,map)cycle)

let detect_coupled_swaps ~check net =
  let observed=Array.make (Array.length net.Petri.places) false in
  let g=graph ~check ~refine_colors:false ~observed net in
  let certificates=ref [] in
  ignore(coupled_candidates ~check ~on_family:(fun family swaps->
    certificates:=(family,swaps)::!certificates)g);
  List.rev !certificates

let detect_all_coupled ~check ?transition_labels ~observed net =
  let g=graph ~check ~refine_colors:false ?transition_labels ~observed net in
  coupled_families ~check ~all_axes:true g

let detect_local ~check net =
  let observed=Array.make (Array.length net.Petri.places) false in
  local_families ~check (graph ~check ~observed net)

(* Full verified generators may move places outside the named process
   families (for instance, a message indexed by two processes). Use the
   actual permutations to build the place orbits, without enumerating the
   group. Local families already certify the exchanges of corresponding
   component roles. *)
let place_orbits ~check ~places ~generators ~local_families =
  let parent=Array.init places Fun.id and rank=Array.make places 0 in
  let rec root p =
    if parent.(p)=p then p else
    let r=root parent.(p) in parent.(p)<-r;r in
  let join p q =
    let p=root p and q=root q in
    if p<>q then
      if rank.(p)<rank.(q) then parent.(p)<-q
      else begin
        parent.(q)<-p;
        if rank.(p)=rank.(q) then rank.(p)<-rank.(p)+1
      end in
  List.iter(fun permutation->
    check();
    Array.iteri join permutation)generators;
  List.iter(fun family->
    check();
    if family.local && Array.length family.members>1 then
      Array.iter(fun member->Array.iter2 join family.members.(0) member)family.members
  )local_families;
  let members=Array.make places [] in
  for p=places-1 downto 0 do
    let r=root p in members.(r)<-p::members.(r)
  done;
  Array.init places(fun p->members.(root p))

(* Verify color-derived population candidates without building the global
   place/transition refinement graph. A set of star transpositions generates
   the full permutation group of each family. *)
let verify_population_families ~check (net:Petri.t) families =
  let counts=incidence_counts ~check net in
  let adjacent=Array.make (Array.length net.places) [] in
  Array.iteri(fun t (tr:Petri.transition)->
      check();
      List.iter(fun p->adjacent.(p)<-t::adjacent.(p))(Petri.Arcs.touched tr)
    )net.transitions;
  let verify_swap first second =
    if Array.length first<>Array.length second then false else
    let permutation=Hashtbl.create (2*Array.length first) in
    let valid=ref true in
    Array.iteri(fun role p->
        check();
        let q=second.(role) in
        if p<0 || q<0 || p>=Array.length net.places || q>=Array.length net.places ||
           p=q || not(Z.equal net.places.(p).initial net.places.(q).initial) ||
           Hashtbl.mem permutation p || Hashtbl.mem permutation q then valid:=false
        else begin Hashtbl.add permutation p q;Hashtbl.add permutation q p end
      )first;
    if not !valid then false else begin
      let affected=Hashtbl.create (4*Array.length first) in
      Hashtbl.iter(fun p _->List.iter(fun t->Hashtbl.replace affected t ())adjacent.(p))permutation;
      let map p=Option.value ~default:p(Hashtbl.find_opt permutation p) in
      let arcs xs=List.map(fun(p,w)->map p,w)xs |> List.sort compare in
      Hashtbl.fold(fun t _ ok->
          check();
          ok && let tr=net.transitions.(t) in
          Incidence_counts.find_opt counts (0,tr.pre,tr.post)=
          Incidence_counts.find_opt counts (0,arcs tr.pre,arcs tr.post)
        )affected true
    end in
  List.filter(fun family->
      let members=family.members in
      Array.length members>1 &&
      let initial=members.(0) in
      let rec swaps i=i=Array.length members || (verify_swap initial members.(i) && swaps (i+1)) in
      swaps 1
    )families

let to_json (net:Petri.t) families =
  `List(List.map(fun family->
    `Assoc["copies",`Int(Array.length family.members);"local",`Bool family.local;
      "processes",`List(Array.to_list(Array.map(fun places->
        `List(Array.to_list(Array.map(fun i->`String net.places.(i).id)places)))family.members))]
    )families)
