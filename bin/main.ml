let width = ref 4
let height = ref 4
let aligned = ref 4
let gravity = ref false
let implementation = ref "table"
let report_c_stats = ref false

let options = [
  "--width", Arg.Set_int width, "Nombre de colonnes (défaut : 4)";
  "--height", Arg.Set_int height, "Nombre de lignes (défaut : 4)";
  "--align", Arg.Set_int aligned, "Nombre de pions à aligner (défaut : 4)";
  "--gravity", Arg.Set gravity, "Activer la gravité";
  "--c-stats", Arg.Set report_c_stats, "Afficher le nombre d'appels OCaml vers C";
  "--implementation", Arg.Symbol (["plain"; "complemented"; "table"; "c"; "c64"; "c65"; "c66"; "c67"; "c68"], fun value -> implementation := value),
    "plain, complemented, table, c, c64, c65, c66, c67 ou c68 (défaut : table)";
]

let () =
  Arg.parse options (fun arg -> raise (Arg.Bad ("Argument inconnu : " ^ arg)))
    "Calcul des plateaux de puissance 4";
  if !width <= 0 || !height <= 0 || !aligned <= 0 || !aligned > max !width !height then begin
    prerr_endline "Dimensions et alignement invalides";
    exit 2
  end;
  let module B = (val (match !implementation with
    | "plain" -> (module Robdds.Plain.Make (Connect4.Case) : Robdds.Intf.S with type var = Connect4.Case.t)
    | "complemented" -> (module Robdds.Complemented.Make (Connect4.Case) : Robdds.Intf.S with type var = Connect4.Case.t)
    | "table" -> (module Robdds.Table.Make (Connect4.Case) : Robdds.Intf.S with type var = Connect4.Case.t)
    | ("c" | "c64" | "c65" | "c66" | "c67" | "c68") as name ->
        let module Indexed = Connect4.Case.Indexed (struct let width = !width let height = !height end) in
        (match name with
        | "c" -> (module Robdds.C_simple.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c64" -> (module Robdds.C64.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c65" -> (module Robdds.C65.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c66" -> (module Robdds.C66.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c67" -> (module Robdds.C67.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c68" -> (module Robdds.C68.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | _ -> assert false)
    | _ -> assert false)) in
  let module Solver = Connect4.Solver.Make (B) in
  let c_calls_before = Robdds.C_stats.external_calls () in
  let _, allvars, layers, (won, lost, draw) = Solver.won !gravity !width !height !aligned in
  Format.printf "Couches (affichées du pli le plus profond vers le pli 0) :\n";
  Format.printf "Pli = coups joués depuis le plateau vide ; les colonnes de résultat comptent les positions terminales de ce pli.\n";
  Format.printf "%5s %18s %20s %20s %14s\n"
    "pli" "non terminales" "gagnées dernier coup" "gagnées adversaire" "nulles";
  let last_ply = List.length layers - 1 in
  List.iteri (fun row (_, states, won, lost, draw) ->
    let ply = last_ply - row in
    Format.printf "%5d %18d %20d %20d %14d\n" ply (B.count allvars states)
      (B.count allvars won) (B.count allvars lost) (B.count allvars draw)
  ) layers;
  Format.printf "NEGAMAX (positions non terminales classées) => won:%10d lost:%10d draw:%10d\n"
    (B.count allvars won) (B.count allvars lost) (B.count allvars draw);
  (* Le ROBDD résultat est évalué sur l'affectation vide de l'état courant,
     exactement la graine passée à Solver.won : toutes les cases sont vides. *)
  let empty_board _ = false in
  if B.fetch empty_board won then
    Format.printf "Résultat depuis la position initiale (plateau vide, premier joueur aux traits) : le premier joueur peut forcer la victoire.\n"
  else if B.fetch empty_board lost then
    Format.printf "Résultat depuis la position initiale (plateau vide, premier joueur aux traits) : le second joueur peut forcer la victoire.\n"
  else if B.fetch empty_board draw then
    Format.printf "Résultat depuis la position initiale (plateau vide, premier joueur aux traits) : la partie est nulle avec un jeu optimal.\n"
  else
    failwith "Le plateau initial n'appartient à aucun résultat du solveur";
  if !report_c_stats then
    Format.printf "BENCH_C_CALLS_TOTAL %d\n" (Robdds.C_stats.external_calls () - c_calls_before)
