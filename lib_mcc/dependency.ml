(* Shared structural dependencies for transition planning and component analysis. *)
type transition = {
  id : string;
  pre_places : int list;
  post_places : int list;
  guard_places : int list;
  overflow_places : int list;
  read_places : int list;
  write_places : int list;
  read_support : int list;
  write_support : int list;
  support : int list;
}

type t = {
  transitions : transition array;
  place_support : int list array;
  version : string;
}

type cone = {
  places : int list;
  transitions : int list;
  layers : int;
  complete : bool;
}

let unique xs = List.sort_uniq Int.compare xs
let union xs ys = unique (xs @ ys)

let make ?(check=(fun () -> ())) ~net ~place_support ~place_variables () =
  if Array.length place_support <> Array.length net.Petri.places
     || Array.length place_variables <> Array.length net.places then
    invalid_arg "Dependency.make: place array length mismatch";
  let transitions = Array.map (fun (tr : Petri.transition) ->
    check();
    let pre_places = List.map fst tr.pre
    and post_places = List.map fst tr.post
    and write_places = List.filter_map (fun (i, delta) ->
      if Z.equal delta Z.zero then None else Some i) tr.delta in
    let guard_places = pre_places in
    let overflow_places = List.filter_map (fun (i, delta) ->
      if Z.sign delta > 0 then Some i else None) tr.delta in
    let read_places = union guard_places overflow_places in
    let read_support = List.concat_map (fun i -> place_support.(i)) read_places |> unique in
    let write_support = List.concat_map (fun i -> place_variables.(i)) write_places |> unique in
    let support = union read_support write_support in
    {id=tr.id;pre_places;post_places;guard_places;overflow_places;read_places;
     write_places;read_support;write_support;support}
  ) net.transitions in
  let material = Array.to_list transitions |> List.map (fun tr ->
    check();
    String.concat "," [tr.id;String.concat "," (List.map string_of_int tr.read_support);
      String.concat "," (List.map string_of_int tr.write_support)])
    |> String.concat ";" in
  {transitions;place_support=Array.map unique place_support;version=Digest.to_hex(Digest.string material)}

let transition (analysis:t) index = analysis.transitions.(index)
let version (analysis:t) = analysis.version

(* Close a target support backwards through transitions that can change it.
   A selected transition contributes all places it reads, including overflow
   checks and affine reconstruction supports already present in the IR. *)
let cone_prefix ~check ~layers ~seed_places ~seed_transitions analysis =
  let places=Array.make(Array.length analysis.place_support)false in
  let selected=Array.make(Array.length analysis.transitions)false in
  List.iter(fun i->if i>=0 && i<Array.length places then places.(i)<-true)seed_places;
  List.iter(fun i->if i>=0 && i<Array.length selected then selected.(i)<-true)seed_transitions;
  let complete=ref false and depth=ref 0 and active=ref true in
  while !active && !depth<layers do
    check(); incr depth;
    Array.iteri(fun i tr->
      check();
      if not selected.(i) && List.exists(fun place->places.(place))tr.write_places then
        selected.(i)<-true
    )analysis.transitions;
    let added=ref false in
    Array.iteri(fun i tr->if selected.(i) then
      List.iter(fun place->if not places.(place) then (places.(place)<-true;added:=true))
        (union tr.read_places tr.write_places)
    )analysis.transitions;
    if not !added then (complete:=true;active:=false)
  done;
  {places=Array.to_list(Array.mapi(fun i yes->if yes then Some i else None)places)|>List.filter_map Fun.id;
   transitions=Array.to_list(Array.mapi(fun i yes->if yes then Some i else None)selected)|>List.filter_map Fun.id;
   layers= !depth;complete= !complete}

let cone_places (cone:cone)=cone.places
let cone_transitions (cone:cone)=cone.transitions
let cone_layers (cone:cone)=cone.layers
let cone_complete (cone:cone)=cone.complete

let independent (left:transition) (right:transition) =
  let intersects a b=List.exists(fun value->List.mem value b)a in
  not(intersects left.write_places (right.read_places @ right.write_places)
    || intersects right.write_places (left.read_places @ left.write_places))

(* Static ample-set candidate: close a seed under read/write conflicts. The
   caller must apply cycle/visibility provisos or use this only as a probe. *)
let ample_set (analysis:t) seed =
  if seed<0 || seed>=Array.length analysis.transitions then [] else
  let selected=Array.make(Array.length analysis.transitions)false in
  let touching=Hashtbl.create 32 in
  Array.iteri(fun index transition->
    List.iter(fun place->Hashtbl.replace touching place
      (index::Option.value ~default:[](Hashtbl.find_opt touching place)))
      (unique(transition.read_places @ transition.write_places)))analysis.transitions;
  let queue=Queue.create() in
  let add index=if not selected.(index) then (selected.(index)<-true;Queue.add index queue) in
  add seed;
  while not(Queue.is_empty queue) do
    let index=Queue.take queue in
    let transition=analysis.transitions.(index) in
    List.iter(fun place->List.iter add (Option.value ~default:[](Hashtbl.find_opt touching place)))
      (unique(transition.read_places @ transition.write_places))
  done;
  Array.to_list(Array.mapi(fun i yes->if yes then Some i else None)selected)|>List.filter_map Fun.id
