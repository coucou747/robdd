module Indexed_square = Chess.Square.Indexed (struct let size = 8 end)

let () =
  if Array.length Sys.argv <> 2 then failwith "Une implémentation est requise";
  let module B = (val (match Sys.argv.(1) with
    | "plain" -> (module Robdds.Plain.Make (Chess.Square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "complemented" -> (module Robdds.Complemented.Make (Chess.Square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "table" -> (module Robdds.Table.Make (Chess.Square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c" -> (module Robdds.C_simple.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c64" -> (module Robdds.C64.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c65" -> (module Robdds.C65.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c66" -> (module Robdds.C66.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c67" -> (module Robdds.C67.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | "c68" -> (module Robdds.C68.Make (Indexed_square) : Robdds.Intf.S with type var = Chess.Square.t)
    | s -> failwith ("Implémentation inconnue : " ^ s))) in
  let module Problem = Chess.Board.Make (B) in
  let bdd = Problem.position ~queens:true 8 in
  let solutions = B.count (Problem.squares 8) bdd in
  if solutions <> 92 then failwith (Printf.sprintf "Résultat incorrect : %d solutions" solutions);
  Printf.printf "BENCH_RESULT %d\n%!" solutions
