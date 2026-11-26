type place_class = int array
type transition_class = int array
type t = { places : place_class list; transitions : transition_class list }

let classes count key =
  let groups = Hashtbl.create count in
  for i = 0 to count - 1 do
    let k = key i in
    Hashtbl.replace groups k (i :: Option.value ~default:[] (Hashtbl.find_opt groups k))
  done;
  Hashtbl.to_seq_values groups |> List.of_seq
  |> List.filter_map (function _ :: _ :: _ as xs -> Some (Array.of_list (List.rev xs)) | _ -> None)
  |> List.sort (fun a b -> Int.compare a.(0) b.(0))

let find (net : Net.t) (inc : Incidence.t) =
  let places=classes (Array.length net.places) (fun i->
    net.places.(i).initial,inc.incoming.(i),inc.outgoing.(i)) in
  let transitions=classes (Array.length net.transitions) (fun i->
    let tr=net.transitions.(i) in tr.pre,tr.post) in
  {places;transitions}
