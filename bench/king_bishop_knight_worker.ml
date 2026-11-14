let workers = ref 4
let segments = ref 256
module V = Chess.King_bishop_knight.Var
module type Bdd = Robdds.Intf.S with type var = V.t
let () =
  let backend = ref "" and max_plies = ref None in
  Arg.parse ["--workers", Arg.Set_int workers, "Travailleurs c68MT (défaut : 4)";
    "--segments", Arg.Set_int segments, "Segments c68MT (défaut : 256)";
    "--max-plies", Arg.Int (fun n -> max_plies := Some n), "Limite en demi-coups"]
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
    | "c68mt" -> (module Robdds.C68MT.Make(struct let workers = !workers let segments = !segments end)(V) : Bdd)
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
  Printf.printf "BENCH_COUNTS %d %d %d %d\n%!" ww (Option.value wd ~default:(-1)) bw (Option.value bd ~default:(-1));
  Printf.printf "BENCH_EXTERNAL_CALLS %d\n%!" (Robdds.C_stats.external_calls ());
  if !backend = "c68mt" then begin
    let s = Robdds.C68MT.stats () in
    let wait = Array.fold_left (fun sum (shard:Robdds.C68MT.segment_stats) -> Int64.add sum shard.lock_wait_ns) 0L s.segments in
    let cpu = Array.fold_left (fun sum (worker:Robdds.C68MT.worker_stats) -> Int64.add sum worker.cpu_ns) 0L s.worker_stats in
    Printf.printf "BENCH_C68MT_STATS {\"operations\":%Ld,\"tasks\":%Ld,\"lock_wait_seconds\":%.6f,\"worker_cpu_seconds\":%.6f,\"gc_seconds\":%.6f,\"recovery_pause_seconds\":%.6f,\"recovery_wait_seconds\":%.6f,\"old_purges\":%Ld,\"collections\":%Ld,\"duplicate_creations\":%Ld}\n%!"
      s.operations s.tasks (Int64.to_float wait /. 1e9) (Int64.to_float cpu /. 1e9)
      (Int64.to_float s.gc_ns /. 1e9) (Int64.to_float s.recovery_pause_ns /. 1e9)
      (Int64.to_float s.recovery_wait_ns /. 1e9) s.old_purges s.collections s.duplicate_creations
  end
