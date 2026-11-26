type place = { id : string; initial : Z.t }
type arcs = (int * Z.t) list
type transition = { id : string; pre : arcs; post : arcs; delta : arcs }
type t = { places : place array; transitions : transition array }

exception Invalid_net of string

let rec weight place = function
  | (index,n)::rest when index <= place -> if index=place then n else weight place rest
  | _ -> Z.zero

let normalize arcs =
  let rec combine = function
    | (i,a)::(j,b)::rest when i=j -> combine ((i,Z.add a b)::rest)
    | (i,n)::rest when Z.sign n<>0 -> (i,n)::combine rest
    | _::rest -> combine rest
    | [] -> [] in
  combine (List.sort (fun (i,_) (j,_)->Int.compare i j) arcs)

let transition id pre post =
  let pre=normalize pre and post=normalize post in
  let delta=normalize (List.rev_append (List.map(fun (i,n)->i,Z.neg n)pre) post) in
  {id;pre;post;delta}

let dense_arcs values =
  let arcs=ref [] in
  for i=Array.length values-1 downto 0 do
    if Z.sign values.(i)<>0 then arcs:=(i,values.(i))::!arcs
  done;
  !arcs

let of_dense id pre post =
  if Array.length pre<>Array.length post then raise (Invalid_net ("incidence width mismatch at transition " ^ id));
  transition id (dense_arcs pre) (dense_arcs post)

let touched tr =
  let rec merge pre post=match pre,post with
    | [],rest | rest,[]->List.map fst rest
    | (i,_)::ps,(j,_)::qs when i=j->i::merge ps qs
    | (i,_)::ps,(j,_)::_ when i<j->i::merge ps post
    | _,(j,_)::qs->j::merge pre qs in
  merge tr.pre tr.post

let of_arrays places transitions = {
  places = Array.map (fun (id, initial) -> { id; initial }) places;
  transitions = Array.map (fun (id, pre, post) ->
    if Array.length pre<>Array.length places then raise (Invalid_net ("incidence width mismatch at transition " ^ id));
    of_dense id pre post) transitions;
}

let validate net =
  let places = Hashtbl.create (Array.length net.places) in
  Array.iter (fun (p : place) ->
    if p.id = "" || Hashtbl.mem places p.id then raise (Invalid_net ("duplicate or empty place id: " ^ p.id));
    Hashtbl.add places p.id ();
    if Z.sign p.initial < 0 then raise (Invalid_net ("negative initial marking at " ^ p.id))) net.places;
  let transitions = Hashtbl.create (Array.length net.transitions) in
  Array.iter (fun (t : transition) ->
    if t.id = "" || Hashtbl.mem transitions t.id then raise (Invalid_net ("duplicate or empty transition id: " ^ t.id));
    Hashtbl.add transitions t.id ();
    let check_arcs arcs =
      let previous=ref (-1) in
      List.iter(fun (i,n)->
        if i<= !previous || i>=Array.length net.places then raise (Invalid_net ("invalid incidence at transition " ^ t.id));
        if Z.sign n<=0 then raise (Invalid_net ("nonpositive arc at " ^ t.id));
        previous:=i)arcs in
    check_arcs t.pre; check_arcs t.post
  ) net.transitions
