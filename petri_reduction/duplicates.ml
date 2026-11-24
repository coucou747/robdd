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

let append_row buffer row =
  Array.iter (fun value -> Buffer.add_string buffer (Z.to_string value); Buffer.add_char buffer ',') row

let find (net : Net.t) (inc : Incidence.t) =
  let places = classes (Array.length net.places) (fun i ->
    let b=Buffer.create 64 in
    Buffer.add_string b (Z.to_string net.places.(i).initial); Buffer.add_char b '|';
    append_row b (Incidence.place_row inc.pre i); Buffer.add_char b '|';
    append_row b (Incidence.place_row inc.post i); Buffer.contents b) in
  let transitions = classes (Array.length net.transitions) (fun i ->
    let b=Buffer.create 64 in append_row b inc.pre.(i); Buffer.add_char b '|';
    append_row b inc.post.(i); Buffer.contents b) in
  { places; transitions }
