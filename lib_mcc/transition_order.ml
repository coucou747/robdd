type report = {
  transitions : int;
  incidences : int;
  initial_span : int;
  final_span : int;
  iterations : int;
  comparisons : int;
  comparison_span_before : int;
  comparison_span_after : int;
  comparison_candidate : (int * int) option;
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

let order ?(check=(fun () -> ())) ?(comparisons=[]) ?(comparison_order="auto") ~keys ~supports () =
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
  let rec refine edges remaining current cost iterations =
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
      if candidate_cost < cost then refine edges (remaining - 1) candidate candidate_cost (iterations + 1)
      else current, cost, iterations
    end in
  let baseline, baseline_span, iterations = refine edges 20 initial initial_span 0 in
  let comparison_edges=List.map fst comparisons in
  let comparison_span_before=span ~check count comparison_edges baseline in
  let final,final_span,comparison_span_after,comparison_candidate=
    if comparison_span_before=0 then baseline,baseline_span,comparison_span_before,None
    else
      let weighted=List.concat_map(fun (edge,weight)->List.init weight (fun _->edge))comparisons @ edges in
      let score=span ~check count weighted baseline in
      let candidate,_,_=refine weighted 8 baseline score 0 in
      let transition_cost=span ~check count edges candidate in
      let comparison_cost=span ~check count comparison_edges candidate in
      let costs=Some(transition_cost,comparison_cost) in
      if comparison_order="candidate" ||
         (comparison_order="auto" && comparison_cost<comparison_span_before && transition_cost<=baseline_span+baseline_span/20)
      then candidate,transition_cost,comparison_cost,costs
      else baseline,baseline_span,comparison_span_before,costs in
  final, {transitions=List.length edges;
          incidences=List.fold_left (fun n edge -> n + List.length edge) 0 edges;
          initial_span; final_span; iterations;comparisons=List.length comparisons;
          comparison_span_before;comparison_span_after;comparison_candidate}

let bit_interleave widths order =
  let max_width = Array.fold_left max 0 widths in
  List.init max_width (fun bit ->
    Array.to_list order |> List.filter (fun group -> widths.(group) > bit)
    |> List.map (fun group -> group, bit)) |> List.concat

let report_json report = `Assoc ([
  "algorithm", `String "transition_force";
  "transition_supports", `Int report.transitions;
  "group_incidences", `Int report.incidences;
  "initial_span", `Int report.initial_span;
  "final_span", `Int report.final_span;
  "iterations", `Int report.iterations] @
  (if report.comparisons=0 then [] else [
    "comparison_supports",`Int report.comparisons;
    "comparison_span_before",`Int report.comparison_span_before;
    "comparison_span_after",`Int report.comparison_span_after]) @
  (match report.comparison_candidate with
   | None->[]
   | Some(transition_span,comparison_span)->[
     "comparison_candidate_transition_span",`Int transition_span;
     "comparison_candidate_span",`Int comparison_span]))
