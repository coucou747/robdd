type report = {
  transitions : int;
  incidences : int;
  initial_span : int;
  final_span : int;
  iterations : int;
}

let span ~check count edges order =
  let rank = Array.make count 0 in
  Array.iteri (fun position vertex -> rank.(vertex) <- position) order;
  List.fold_left (fun total edge ->
    check();
    match edge with
    | [] | [_] -> total
    | first :: rest ->
      let low, high = List.fold_left (fun (low, high) vertex ->
        min low rank.(vertex), max high rank.(vertex))
        (rank.(first), rank.(first)) rest in
      total + high - low
  ) 0 edges

let order ?(check=(fun () -> ())) ~keys ~supports () =
  let count = Array.length keys in
  if Array.exists (fun support -> Array.exists (fun vertex -> vertex < 0 || vertex >= count) support) supports then
    invalid_arg "Transition_order.order: support vertex out of range";
  let edges = Array.to_list supports |> List.map (fun support ->
    Array.to_list support |> List.sort_uniq Int.compare) in
  let degree = Array.make count 0 in
  List.iter (fun edge -> List.iter (fun vertex -> degree.(vertex) <- degree.(vertex) + 1) edge) edges;
  let initial = Array.init count Fun.id in
  Array.stable_sort (fun a b ->
    let c = Int.compare degree.(b) degree.(a) in
    if c <> 0 then c else String.compare keys.(a) keys.(b)
  ) initial;
  let initial_span = span ~check count edges initial in
  let rec refine remaining current cost iterations =
    if remaining = 0 || count < 2 then current, cost, iterations else begin
      check();
      let rank = Array.make count 0 in
      Array.iteri (fun position vertex -> rank.(vertex) <- position) current;
      let totals = Array.make count 0. and occurrences = Array.make count 0 in
      List.iter (fun edge -> match edge with
        | [] -> ()
        | _ ->
          let center = List.fold_left (fun sum vertex -> sum +. float rank.(vertex)) 0. edge
            /. float (List.length edge) in
          List.iter (fun vertex -> totals.(vertex) <- totals.(vertex) +. center;
            occurrences.(vertex) <- occurrences.(vertex) + 1) edge
      ) edges;
      let target vertex = if occurrences.(vertex) = 0 then float rank.(vertex)
        else totals.(vertex) /. float occurrences.(vertex) in
      let candidate = Array.copy current in
      Array.stable_sort (fun a b ->
        let c = Float.compare (target a) (target b) in
        if c <> 0 then c else String.compare keys.(a) keys.(b)
      ) candidate;
      let candidate_cost = span ~check count edges candidate in
      if candidate_cost < cost then refine (remaining - 1) candidate candidate_cost (iterations + 1)
      else current, cost, iterations
    end in
  let final, final_span, iterations = refine 20 initial initial_span 0 in
  final, {transitions=List.length edges;
          incidences=List.fold_left (fun n edge -> n + List.length edge) 0 edges;
          initial_span; final_span; iterations}

let bit_interleave widths order =
  let max_width = Array.fold_left max 0 widths in
  List.init max_width (fun bit ->
    Array.to_list order |> List.filter (fun group -> widths.(group) > bit)
    |> List.map (fun group -> group, bit)) |> List.concat

let report_json report = `Assoc [
  "algorithm", `String "transition_force";
  "transition_supports", `Int report.transitions;
  "group_incidences", `Int report.incidences;
  "initial_span", `Int report.initial_span;
  "final_span", `Int report.final_span;
  "iterations", `Int report.iterations]
