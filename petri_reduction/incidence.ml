type t = {
  pre : Z.t array array;
  post : Z.t array array;
  delta : Z.t array array;
  place_transitions : int list array;
  transition_places : int list array;
}

let make (net : Net.t) =
  Net.validate net;
  let places = Array.length net.places and transitions = Array.length net.transitions in
  let pre = Array.init transitions (fun t -> Array.copy net.transitions.(t).pre) in
  let post = Array.init transitions (fun t -> Array.copy net.transitions.(t).post) in
  let delta = Array.init transitions (fun t -> Array.mapi (fun p n -> Z.sub net.transitions.(t).post.(p) n) net.transitions.(t).pre) in
  let place_transitions = Array.make places [] and transition_places = Array.make transitions [] in
  Array.iteri (fun t row -> Array.iteri (fun p d ->
    if not (Z.equal d Z.zero) || not (Z.equal pre.(t).(p) Z.zero) then begin
      place_transitions.(p) <- t :: place_transitions.(p);
      transition_places.(t) <- p :: transition_places.(t)
    end
  ) row) delta;
  { pre; post; delta; place_transitions; transition_places }

let place_row matrix place = Array.map (fun row -> row.(place)) matrix
let transition_column matrix transition = Array.copy matrix.(transition)
