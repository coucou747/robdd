let workers = ref 4
let segments = ref 256
module Indexed_square = Chess.Square.Indexed (struct let size = 8 end)

let () =
  let spec = ref "" in
  Arg.parse ["--workers", Arg.Set_int workers, "Travailleurs c68MT (défaut : 4)";
    "--segments", Arg.Set_int segments, "Segments c68MT (défaut : 256)";
    ] (fun value ->
    if !spec <> "" then raise (Arg.Bad "Un seul backend attendu");
    spec := value) "Benchmark ROBDD";
  if !spec = "" then invalid_arg "Une implémentation est requise";
  let implementation, problem = match String.split_on_char ':' !spec with
    | [implementation] -> implementation, "queens"
    | [implementation; problem] -> implementation, problem
    | _ -> failwith "Implémentation ou problème invalide" in
  let module B = (val (match implementation with
    | "plain" -> (module Robdds.Plain.Make (Chess.Square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "complemented" -> (module Robdds.Complemented.Make (Chess.Square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "table" -> (module Robdds.Table.Make (Chess.Square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c" -> (module Robdds.C_simple.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c64" -> (module Robdds.C64.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c66" -> (module Robdds.C66.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c67" -> (module Robdds.C67.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c68mt" -> (module Robdds.C68MT.Make(struct let workers = !workers let segments = !segments end)(Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c68" -> (module Robdds.C68.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | s -> failwith ("Implémentation inconnue : " ^ s))) in
  let module Problem = Chess.Board.Make (B) in
  let uses_c = List.mem implementation ["c"; "c64"; "c66"; "c67"; "c68"; "c68mt"] in
  let report_c_calls phase =
    if uses_c then Printf.printf "BENCH_C_CALLS_%s %d\n%!" phase (Robdds.C_stats.external_calls ())
    else Printf.printf "BENCH_C_CALLS_%s 0\n%!" phase
  in
  let bdd, expected = match problem with
    | "queens" -> Problem.position ~queens:true 8, 92
    | "rooks" -> Problem.position ~queens:false 8, 40320
    | "knights" -> Problem.knights 8, 379978716
    | _ -> failwith "Problème inconnu" in
  report_c_calls "CONSTRUCTION";
  let solutions = B.count (Problem.squares 8) bdd in
  if solutions <> expected then failwith (Printf.sprintf "Résultat incorrect : %d solutions (attendu %d)" solutions expected);
  Printf.printf "BENCH_RESULT %d\n%!" solutions;
  report_c_calls "TOTAL"
