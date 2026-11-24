type place = { id : string; initial : Z.t }
type transition = { id : string; pre : Z.t array; post : Z.t array }
type t = { places : place array; transitions : transition array }

exception Invalid_net of string

let of_arrays places transitions = {
  places = Array.map (fun (id, initial) -> { id; initial }) places;
  transitions = Array.map (fun (id, pre, post) -> { id; pre = Array.copy pre; post = Array.copy post }) transitions;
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
    if Array.length t.pre <> Array.length net.places || Array.length t.post <> Array.length net.places then
      raise (Invalid_net ("incidence width mismatch at transition " ^ t.id));
    Array.iter (fun n -> if Z.sign n < 0 then raise (Invalid_net ("negative input arc at " ^ t.id))) t.pre;
    Array.iter (fun n -> if Z.sign n < 0 then raise (Invalid_net ("negative output arc at " ^ t.id))) t.post
  ) net.transitions

