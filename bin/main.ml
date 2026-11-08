let width = ref 4
let height = ref 4
let aligned = ref 4
let gravity = ref false
let implementation = ref "table"

let options = [
  "--width", Arg.Set_int width, "Nombre de colonnes (défaut : 4)";
  "--height", Arg.Set_int height, "Nombre de lignes (défaut : 4)";
  "--align", Arg.Set_int aligned, "Nombre de pions à aligner (défaut : 4)";
  "--gravity", Arg.Set gravity, "Activer la gravité";
  "--implementation", Arg.Symbol (["plain"; "complemented"; "table"], fun value -> implementation := value),
    "plain, complemented ou table (défaut : table)";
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
    | _ -> assert false)) in
  let module Solver = Connect4.Solver.Make (B) in
  let _, allvars, layers, (won, lost, draw) = Solver.won !gravity !width !height !aligned in
  Format.printf "%10s %14s %15s %15s\n" "states" "won" "lost" "draw";
  List.iter (fun (_, states, won, lost, draw) ->
    Format.printf "%10d %14d %15d %15d\n" (B.count allvars states)
      (B.count allvars won) (B.count allvars lost) (B.count allvars draw)
  ) layers;
  Format.printf "NEGAMAX => won:%10d lost:%10d draw:%10d\n"
    (B.count allvars won) (B.count allvars lost) (B.count allvars draw)
