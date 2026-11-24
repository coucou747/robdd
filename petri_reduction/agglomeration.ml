type kind = Exclusive | Conserved
type group = { places : int array; coefficients : Z.t array; kind : kind; total : Z.t; exact : bool }

let find (net : Net.t) (invariants : Invariants.t) =
  Array.to_list invariants.Invariants.nonnegative
  |> List.filter_map (fun vector ->
    let places = Array.to_list (Array.mapi (fun i c -> i, c) vector) |> List.filter (fun (_, c) -> Z.sign c > 0) in
    let support = Array.of_list (List.map fst places) and coefficients = Array.of_list (List.map snd places) in
    if Array.length support < 2 then None else
    let total = List.fold_left (fun sum (i, c) -> Z.add sum (Z.mul c net.Net.places.(i).initial)) Z.zero places in
    let exact = true in
    let kind = if Z.leq total Z.one && Array.for_all (fun c -> Z.equal c Z.one) coefficients then Exclusive else Conserved in
    Some { places = support; coefficients; kind; total; exact }
  )
