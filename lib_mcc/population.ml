type group = { size : int; places : int array }

type t = {
  net : Petri.t;
  groups : group list;
  population_places : bool array;
  original : Petri.t;
  original_events : (string, Petri.transition list) Hashtbl.t;
}

(* A local family whose processes always have exactly one private token
   admits a histogram quotient. Shared places and their weighted arcs are
   unchanged. Every quotient firing can be lifted from every marking of
   the corresponding orbit by choosing a process in the source slot. *)
let build ~check (net:Petri.t) (families:Symmetry.family list) =
  let n=Array.length net.places in
  let family_of=Array.make n (-1) in
  let families=Array.of_list(List.filter(fun f->f.Symmetry.local)families) in
  let eligible=Array.mapi(fun family f->
    Array.iter(Array.iter(fun p->family_of.(p)<-family))f.Symmetry.members;
    Array.for_all(fun places->
      Array.fold_left(fun sum p->Z.add sum net.places.(p).initial) Z.zero places
      |> Z.equal Z.one)f.members
  )families in
  Array.iter(fun (tr:Petri.transition)->
    check();
    let private_arcs arcs=List.filter(fun (p,_)->family_of.(p)>=0)arcs in
    let pre=private_arcs tr.pre and post=private_arcs tr.post in
    match pre,post with
    | [],[]->()
    | [p,w],[q,v] when family_of.(p)=family_of.(q) && Z.equal w Z.one && Z.equal v Z.one->()
    | _->List.iter(fun (p,_)->eligible.(family_of.(p))<-false)(pre@post)
  )net.transitions;
  if not(Array.exists Fun.id eligible) then None else
  let representative=Array.init n Fun.id and initial=Petri.initial net in
  Array.iteri(fun family f->
    if eligible.(family) then
      Array.iteri(fun slot p->
        initial.(p)<-Z.zero;
        Array.iter(fun member->
          let original=member.(slot) in
          representative.(original)<-p;
          initial.(p)<-Z.add initial.(p) net.places.(original).initial
        )f.Symmetry.members
      )f.members.(0)
  )families;
  let index=Array.make n (-1) and next=ref 0 in
  let places=Array.to_list(Array.mapi(fun i (p:Petri.place)->
    if representative.(i)<>i then None else begin
      index.(i)<- !next;
      incr next;
      Some {p with initial=initial.(i)}
    end)net.places) |> List.filter_map Fun.id |> Array.of_list in
  let groups=Array.to_list(Array.mapi(fun family f->
    if not eligible.(family) then None else
    Some {size=Array.length f.Symmetry.members;places=Array.map (Array.get index) f.members.(0)}
  )families) |> List.filter_map Fun.id in
  let population_places=Array.make (Array.length places) false in
  List.iter(fun group->Array.iter(fun p->population_places.(p)<-true)group.places)groups;
  let original_events=Hashtbl.create (Array.length net.transitions) in
  let signatures=Hashtbl.create 32 in
  let transitions=Array.to_list(Array.map(fun (tr:Petri.transition)->
    check();
    let map arcs=List.map(fun (p,w)->index.(representative.(p)),w)arcs in
    let quotient=Petri.Arcs.transition tr.id (map tr.pre) (map tr.post) in
    if List.exists(fun p->population_places.(index.(representative.(p))))
         (Petri.Arcs.touched tr) then begin
      let signature=quotient.pre,quotient.post in
      match Hashtbl.find_opt signatures signature with
      | Some id->
        Hashtbl.replace original_events id (tr::Hashtbl.find original_events id);
        None
      | None->
        Hashtbl.add signatures signature tr.id;
        Hashtbl.add original_events tr.id [tr];
        Some quotient
    end else begin
      Hashtbl.add original_events tr.id [tr];
      Some quotient
    end
  )net.transitions) |> List.filter_map Fun.id |> Array.of_list in
  (* Metadata such as NUPN describes the original places. *)
  Some {net={places;transitions;metadata=[]};groups;population_places;original=net;original_events}

let lift ~check quotient transitions =
  let initial=Petri.initial quotient.original in
  let _,events,markings=List.fold_left(fun (marking,events,markings) id->
    check();
    match List.find_opt(fun tr->Petri.enabled tr marking)(Hashtbl.find quotient.original_events id) with
    | None->Status.fail Internal_error "population firing has no original witness"
    | Some tr->
      let next=Petri.fire tr marking in
      next,tr.id::events,next::markings
  )(initial,[],[initial])transitions in
  List.rev events,List.rev markings

module Count(B:Robdds.Intf.S with type var=int) = struct
  open B

  (* A histogram (n1,...,nk) stands for N!/(n1!...nk!) labelled
     markings. Initial marking invariance makes each reachable orbit
     reachable in full. Split only on population coordinates; the ordinary
     count at each leaf accounts for all remaining places symbolically. *)
  let create ~check quotient ~coordinate ~count =
    let groups=List.map(fun group->
      group.size,List.init (Array.length group.places-1)(fun slot->
        Array.init(group.size+1)(fun n->lazy(coordinate group.places.(slot) n)))
    )quotient.groups in
    let rec visit groups set =
      if equals set f then Z.zero else
      match groups with
      | []->count set
      | (size,coordinates)::rest->slots rest size coordinates set
    and slots rest remaining coordinates set =
      if equals set f then Z.zero else
      match coordinates with
      | []->visit rest set
      | coordinate::tail->
        let sum=ref Z.zero and choose=ref Z.one in
        for n=0 to remaining do
          check();
          let subset=set &&& Lazy.force coordinate.(n) in
          sum:=Z.add !sum (Z.mul !choose (slots rest (remaining-n) tail subset));
          if n<remaining then
            choose:=Z.divexact (Z.mul !choose (Z.of_int(remaining-n))) (Z.of_int(n+1))
        done;
        !sum in
    visit groups
end
