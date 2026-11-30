type t = { transitions : int list; power_count : int }

(* A projection onto 1-safe places identifies changes in control state.
   A net displacement in the remaining places makes repetition useful. *)
let find ~check (net : Petri.t) (reduction : Reduction.t) =
  let transitions = net.transitions in
  let place_count = Array.length net.places in
  let controls = Array.mapi (fun i bound ->
      (Reduction.invariant_bounds reduction).(i) && Z.equal bound Z.one) (Reduction.bounds reduction) in
  let enabled i = not (Reduction.disabled_transitions reduction).(i) in
  let readers = Array.make place_count [] in
  Array.iteri (fun i (transition : Petri.transition) ->
      if enabled i then List.iter (fun (place, _) ->
          readers.(place) <- i :: readers.(place)) transition.pre) transitions;
  let successors = Array.make (Array.length transitions) None in
  let remaining = ref 4096 in
  let successors_of i =
    match successors.(i) with
    | Some row -> row
    | None ->
      let row = List.concat_map (fun (place, delta) ->
          if Z.sign delta <= 0 then [] else
          (* Very common prerequisites are poor evidence of a short cycle. *)
          let rec small count = function
            | [] -> true
            | _ when count = 0 -> false
            | _ :: tail -> small (count - 1) tail in
          let users = readers.(place) in
          if small 12 users then users else []) transitions.(i).delta
        |> List.sort_uniq Int.compare in
      successors.(i) <- Some row;
      row in
  let score path =
    let displacement = Hashtbl.create 8 in
    let moves_control = ref false in
    List.iter (fun i ->
        List.iter (fun (place, delta) ->
            if controls.(place) then moves_control := true;
            let previous = Option.value ~default:Z.zero (Hashtbl.find_opt displacement place) in
            Hashtbl.replace displacement place (Z.add previous delta)) transitions.(i).delta) path;
    let balanced = Hashtbl.fold (fun place delta ok ->
        ok && (not controls.(place) || Z.equal delta Z.zero)) displacement true in
    if balanced && (!moves_control || List.length path = 1) then
      let repetitions = Hashtbl.fold (fun place delta limit ->
          if Z.equal delta Z.zero then limit else
          let count = Z.div (Reduction.bounds reduction).(place) (Z.abs delta) in
          Some (match limit with None -> count | Some old -> Z.min old count)) displacement None in
      match repetitions with
      | Some count when Z.geq count (Z.of_int 16) ->
        Some (!moves_control, count, { transitions = path; power_count = min 24 (Z.numbits count) })
      | _ -> None
    else None in
  let candidates = ref [] in
  let record path = Option.iter (fun candidate -> candidates := candidate :: !candidates) (score path) in
  let rec visit first last path length =
    if !remaining > 0 then begin
      decr remaining;
      check ();
      let next = successors_of last in
      if length = 1 || List.mem first next then record (List.rev path);
      if length < 4 then List.iter (fun i ->
          if i > first && not (List.mem i path) then visit first i (i :: path) (length + 1)) next
    end in
  Array.iteri (fun i _ -> if enabled i then visit i i [i] 1) transitions;
  let compare (control_a, count_a, a) (control_b, count_b, b) =
    let by_control = Bool.compare control_b control_a in
    if by_control <> 0 then by_control else
    let by_count = Z.compare count_b count_a in
    if by_count <> 0 then by_count else Stdlib.compare a.transitions b.transitions in
  List.sort compare !candidates |> List.to_seq |> Seq.take 8 |> List.of_seq
  |> List.map (fun (_, _, candidate) -> candidate)
