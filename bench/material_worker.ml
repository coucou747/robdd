module E=Chess.Endgames
module M=Chess.Material_endgames
let max_pieces = ref 3
let variable_order = ref "interleaved"
let () =
  Arg.parse ["--max-pieces", Arg.Set_int max_pieces,
             "Nombre maximal de pièces, deux rois inclus (2 à 20, défaut : 3)";
             "--variable-order", Arg.Symbol (["interleaved"; "separated"], (:=) variable_order),
             "Ordre des copies : interleaved (défaut) ou separated"]
    (fun arg -> raise (Arg.Bad ("Argument inconnu : " ^ arg)))
    "material_worker --max-pieces N";
  if !max_pieces < 2 || !max_pieces > 20 then begin
    prerr_endline "--max-pieces doit être compris entre 2 et 20 (capacité C68)";
    exit 2
  end
module Config=struct
  let max_pieces = !max_pieces
  let squares=List.init 64 (fun s -> s mod 8,s/8)
end
module V=M.Variables_with_order(Config)(struct
  let order = if !variable_order = "separated" then M.Boards_separated else M.Interleaved
end)
module B=Robdds.C68.Make(V)
module G=M.Make(B)(Config)
let code=function E.King -> "K" | E.Queen -> "Q" | E.Rook -> "R" | E.Bishop -> "B" | E.Knight -> "N" | E.Pawn -> "P"
let color=function E.White -> "white" | E.Black -> "black"
let ()=
  List.iter (fun material ->
    Gc.full_major ();
    let name=String.concat "" (List.filter_map (fun (c,p) -> if c=E.White then Some (code p) else None) material) ^ "v" ^
      String.concat "" (List.filter_map (fun (c,p) -> if c=E.Black then Some (code p) else None) material) in
    Printf.eprintf "Génération C68 : %s…\n%!" name;
    let start=Unix.gettimeofday () in
    let table=G.solve material in
    let generated=Unix.gettimeofday () in
    if not table.report.complete then failwith "table incomplète";
    let module S=(val table.states : G.Assignment) in
    let count=B.count (S.variables E.Current) in
    let counts side=
      let v=G.values table side in
      let valid=count v.valid and win=count v.win and lose=count v.lose and draw=count v.draw in
      if win+lose+draw<>valid then failwith "partition incorrecte";
      Printf.sprintf "{\"valid\":%d,\"win\":%d,\"lose\":%d,\"draw\":%d,\"mate\":%d,\"stalemate\":%d}"
        valid win lose draw (count v.mate) (count v.stalemate) in
    let white=counts E.White and black=counts E.Black in
    let finished=Unix.gettimeofday () in
    let piece,piece_color=match List.filter (fun (_,p) -> p<>E.King) material with
      | [] -> "none","none" | [c,p] -> code p,color c | _ -> "multiple","mixed" in
    let cache_json (s : Robdds.C_stats.c68_cache_stats) =
      Printf.sprintf "{\"new_size\":%Ld,\"old_size\":%Ld,\"hits_new\":%Ld,\"hits_old\":%Ld,\"misses\":%Ld,\"promotions\":%Ld,\"rotations\":%Ld,\"live_nodes\":%Ld}"
        s.new_size s.old_size s.hits_new s.hits_old s.misses s.promotions s.rotations s.live_nodes in
    let cache=cache_json (Robdds.C_stats.c68_cache_stats Robdds.C_stats.C68) in
    let ae=Robdds.C_stats.c68_and_exists_cache_stats Robdds.C_stats.C68 in
    let ae_cache=Printf.sprintf "{\"cache\":%s,\"variable_set_changes\":%Ld}" (cache_json ae.cache) ae.variable_set_changes in
    Printf.printf "{\"name\":\"%s\",\"piece\":\"%s\",\"piece_color\":\"%s\",\"generation_seconds\":%.6f,\"count_seconds\":%.6f,\"iterations\":%d,\"white\":%s,\"black\":%s,\"and_cache\":%s,\"and_exists_cache\":%s}\n%!"
      name piece piece_color (generated-.start) (finished-.generated) table.report.iterations white black cache ae_cache
  ) (M.enumerate_materials ~max_pieces:Config.max_pieces ())
