type result = { values : (int * Z.t) list; disabled_transitions : int list }

let find (net : Net.t) (inc : Incidence.t) =
  let values = ref [] in
  Array.iteri (fun p place ->
    if Array.for_all (fun row -> Z.equal row.(p) Z.zero) inc.delta then
      values := (p, place.Net.initial) :: !values
  ) net.places;
  let fixed = Array.make (Array.length net.places) None in
  List.iter (fun (p, v) -> fixed.(p) <- Some v) !values;
  let disabled_transitions = ref [] in
  Array.iteri (fun t (row : Net.transition) ->
    if List.exists (fun (p, value) -> Z.gt row.pre.(p) value) !values then
      disabled_transitions := t :: !disabled_transitions
  ) net.transitions;
  { values = List.rev !values; disabled_transitions = List.rev !disabled_transitions }
