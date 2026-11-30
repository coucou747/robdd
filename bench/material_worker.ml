let only_material = ref ""
let implementation = ref "c68"
let workers = ref 4
let segments = ref 256
module E=Chess.Endgames
module M=Chess.Material_endgames
let max_pieces = ref 3
let variable_order = ref "interleaved"
let canonicalization = ref "auto"
let copies = ref 0
let () =
  Arg.parse ["--material", Arg.Set_string only_material, "Matériel à mesurer (défaut : tous)";"--workers", Arg.Set_int workers, "Travailleurs c68MT (défaut : 4)";
    "--segments", Arg.Set_int segments, "Segments c68MT (défaut : 256)";
    "--implementation",Arg.Symbol(["c68";"c68mt"],(:=) implementation),"Backend (défaut : c68)";"--max-pieces", Arg.Set_int max_pieces,
             "Nombre maximal de pièces, deux rois inclus (2 à 20, défaut : 3)";
             "--variable-order", Arg.Symbol (["interleaved"; "separated"; "coordinates"], (:=) variable_order),
             "Ordre des variables : interleaved (défaut), separated ou coordinates";
             "--canonicalization", Arg.Symbol ("auto"::Robdds.Quotient.strategies,(:=) canonicalization), "Stratégie canonique";
             "--copies", Arg.Set_int copies, "Nombre de copies (2 ou 3 ; automatique par défaut)"]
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
module Options=struct
  let strategy=if !canonicalization="auto" then Chess.Symetries.default_strategy else Robdds.Quotient.of_string !canonicalization
  let copies=if !copies=0 then Robdds.Quotient.copies strategy else !copies
  let order=match !variable_order with
    | "separated" -> M.Boards_separated
    | "coordinates" -> M.Coordinates_interleaved
    | _ -> M.Interleaved
end
let ()=if (Options.copies<>2 && Options.copies<>3) ||
          (Options.strategy<>Robdds.Quotient.Uncanonicalized && Options.copies<>3) ||
          Options.copies*(6*Config.max_pieces+4)>256 then
  (prerr_endline "Configuration de copies incompatible avec C68";exit 2)
module V=M.Variables_with_copies(Config)(Options)
module B=(val (if !implementation="c68mt" then (module Robdds.C68MT.Make(struct let workers = !workers let segments = !segments end)(V) : Robdds.Intf.S with type var = V.t) else (module Robdds.C68.Make(V) : Robdds.Intf.S with type var = V.t)))
module G=M.Make_with_options(B)(Config)(Options)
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
    let group_size,relation_seconds,raw_transition_seconds,transition_seconds,expansion_seconds,canonical_valid =
      if Options.strategy=Robdds.Quotient.Uncanonicalized then 1,0.,0.,0.,0.,count (G.values table E.White).valid else
      let group,ctx=G.context material in
      let module Q=Robdds.Quotient.Make(B) in
      let stats=Q.stats ctx in
      List.length group,stats.relation_seconds,stats.raw_transition_seconds,stats.transition_seconds,stats.expansion_seconds,
      count (G.canonical_values table E.White).valid in
    let piece,piece_color=match List.filter (fun (_,p) -> p<>E.King) material with
      | [] -> "none","none" | [c,p] -> code p,color c | _ -> "multiple","mixed" in
    let cache_json (s : Robdds.C_stats.c68_cache_stats) =
      Printf.sprintf "{\"new_size\":%Ld,\"old_size\":%Ld,\"hits_new\":%Ld,\"hits_old\":%Ld,\"misses\":%Ld,\"promotions\":%Ld,\"rotations\":%Ld,\"live_nodes\":%Ld}"
        s.new_size s.old_size s.hits_new s.hits_old s.misses s.promotions s.rotations s.live_nodes in
    let cache=if !implementation="c68mt" then "null" else cache_json (Robdds.C_stats.c68_cache_stats Robdds.C_stats.C68) in
    let ae=Robdds.C_stats.c68_and_exists_cache_stats Robdds.C_stats.C68 in
    let ae_cache=if !implementation="c68mt" then "null" else Printf.sprintf "{\"cache\":%s,\"variable_set_changes\":%Ld}" (cache_json ae.cache) ae.variable_set_changes in
    Printf.printf "{\"name\":\"%s\",\"piece\":\"%s\",\"piece_color\":\"%s\",\"generation_seconds\":%.6f,\"count_seconds\":%.6f,\"iterations\":%d,\"white\":%s,\"black\":%s,\"and_cache\":%s,\"and_exists_cache\":%s,\"canonicalization\":\"%s\",\"copies\":%d,\"symmetry_group_size\":%d,\"canonical_valid_white\":%d,\"canonical_relation_seconds\":%.6f,\"raw_transition_seconds\":%.6f,\"canonical_transition_seconds\":%.6f,\"expansion_seconds\":%.6f}\n%!"
      name piece piece_color (generated-.start) (finished-.generated) table.report.iterations white black cache ae_cache (Robdds.Quotient.to_string Options.strategy) Options.copies group_size canonical_valid relation_seconds raw_transition_seconds transition_seconds expansion_seconds
  ) (M.enumerate_materials ~max_pieces:Config.max_pieces () |> List.filter (fun material ->
    !only_material = "" || !only_material =
      String.concat "" (List.filter_map (fun (c,p) -> if c=E.White then Some (code p) else None) material) ^ "v" ^
      String.concat "" (List.filter_map (fun (c,p) -> if c=E.Black then Some (code p) else None) material)))
