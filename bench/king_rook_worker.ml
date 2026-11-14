let workers = ref 4
let segments = ref 256
module V = Chess.King_rook_symbolic.Var
module type Bdd = Robdds.Intf.S with type var = V.t
let () =
  let name = ref "" in
  Arg.parse ["--workers", Arg.Set_int workers, "Travailleurs c68MT (défaut : 4)";
    "--segments", Arg.Set_int segments, "Segments c68MT (défaut : 256)";
    ] (fun value ->
    if !name <> "" then raise (Arg.Bad "Un seul backend attendu");
    name := value) "Benchmark ROBDD";
  if !name = "" then invalid_arg "Une implémentation est requise";
  let name = !name in
  let module B = (val (match name with
    | "plain" -> (module Robdds.Plain.Make(V) : Bdd)
    | "complemented" -> (module Robdds.Complemented.Make(V) : Bdd)
    | "table" -> (module Robdds.Table.Make(V) : Bdd)
    | "c" -> (module Robdds.C_simple.Make(V) : Bdd)
    | "c64" -> (module Robdds.C64.Make(V) : Bdd)
    | "c65" -> (module Robdds.C65.Make(V) : Bdd)
    | "c66" -> (module Robdds.C66.Make(V) : Bdd)
    | "c67" -> (module Robdds.C67.Make(V) : Bdd)
    | "c68mt" -> (module Robdds.C68MT.Make(struct let workers = !workers let segments = !segments end)(V) : Bdd)
    | "c68" -> (module Robdds.C68.Make(V) : Bdd)
    | "c68-noalloc" -> (module Robdds.C68_noalloc.Make(V) : Bdd)
    | _ -> invalid_arg ("Implémentation inconnue : " ^ name))) in
  let module Solver = Chess.King_rook_symbolic.Make(B) in
  let result = Solver.count_only () in
  Printf.printf "BENCH_COUNTS %d %d %d %d\n%!" result.white.winning result.white.drawn
    result.black.winning result.black.drawn
