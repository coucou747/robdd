let workers = ref 4
let segments = ref 256
let board_size = ref 8

let () =
  let spec = ref "" in
  Arg.parse ["--workers", Arg.Set_int workers, "Travailleurs c68MT (défaut : 4)";
    "--segments", Arg.Set_int segments, "Segments c68MT (défaut : 256)";
    "--size", Arg.Set_int board_size, "Taille N pour les reines (défaut : 8)";
    ] (fun value ->
    if !spec <> "" then raise (Arg.Bad "Un seul backend attendu");
    spec := value) "Benchmark ROBDD";
  if !spec = "" then invalid_arg "Une implémentation est requise";
  let implementation, problem = match String.split_on_char ':' !spec with
    | [implementation] -> implementation, "queens"
    | [implementation; problem] -> implementation, problem
    | _ -> failwith "Implémentation ou problème invalide" in
  let size = !board_size in
  let queen_counts = [|0;1;0;0;2;10;4;40;92;352;724;2680;14200|] in
  if size<1 || size>=Array.length queen_counts || (problem<>"queens" && size<>8) then
    invalid_arg "Taille non prise en charge";
  let module Indexed_square = Chess.Square.Indexed (struct let size = size end) in
  let module B = (val (match implementation with
    | "plain" -> (module Robdds.Plain.Make (Chess.Square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "complemented" -> (module Robdds.Complemented.Make (Chess.Square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "table" -> (module Robdds.Table.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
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
    | "queens" -> Problem.position ~queens:true size, queen_counts.(size)
    | "rooks" -> Problem.position ~queens:false 8, 40320
    | "knights" -> Problem.knights 8, 379978716
    | _ -> failwith "Problème inconnu" in
  report_c_calls "CONSTRUCTION";
  let solutions = B.count (Problem.squares size) bdd in
  if solutions <> expected then failwith (Printf.sprintf "Résultat incorrect : %d solutions (attendu %d)" solutions expected);
  Printf.printf "BENCH_RESULT %d\n%!" solutions;
  report_c_calls "TOTAL"
