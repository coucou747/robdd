module V = Chess.King_bishop_knight.Var
module type Bdd = Robdds.Intf.S with type var = V.t
let () =
  let backend = ref "" and max_plies = ref None in
  Arg.parse ["--max-plies", Arg.Int (fun n -> max_plies := Some n), "Limite en demi-coups"]
    (fun name -> if !backend = "" then backend := name else raise (Arg.Bad "Un seul backend attendu"))
    "Benchmark roi, fou et cavalier contre roi";
  let module B = (val (match !backend with
    | "plain" -> (module Robdds.Plain.Make(V) : Bdd)
    | "complemented" -> (module Robdds.Complemented.Make(V) : Bdd)
    | "table" -> (module Robdds.Table.Make(V) : Bdd)
    | "c" -> (module Robdds.C_simple.Make(V) : Bdd)
    | "c64" -> (module Robdds.C64.Make(V) : Bdd)
    | "c65" -> (module Robdds.C65.Make(V) : Bdd)
    | "c66" -> (module Robdds.C66.Make(V) : Bdd)
    | "c67" -> (module Robdds.C67.Make(V) : Bdd)
    | "c68" -> (module Robdds.C68.Make(V) : Bdd)
    | "c68-noalloc" -> (module Robdds.C68_noalloc.Make(V) : Bdd)
    | _ -> invalid_arg "Backend inconnu")) in
  let module S = Chess.King_bishop_knight.Make(B) in
  let on_layer layer =
    let color = if layer.S.turn = Chess.King_bishop_knight.White then "white" else "black" in
    Printf.printf "BENCH_LAYER %s %d %d\n%!" color layer.plies layer.positions in
  let result = S.build ?max_plies:!max_plies ~on_layer () in
  let ww,wd,bw,bd = S.totals ~present_only:true result in
  Printf.printf "BENCH_COMPLETE %b\n" (S.complete result);
  Printf.printf "BENCH_COUNTS %d %d %d %d\n%!" ww (Option.value wd ~default:(-1)) bw (Option.value bd ~default:(-1))
