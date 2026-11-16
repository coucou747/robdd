let encoding = ref "classic"
let workers = ref 4
let segments = ref 256
let canonicalization=ref "auto"
let copies=ref 0
let width = ref 4
let height = ref 4
let aligned = ref 4
let gravity = ref false
let implementation = ref "table"
let report_c_stats = ref false
let perft = ref false
let profile_c68 = ref false

let options = [
  "--encoding", Arg.Symbol (["classic";"bock";"bock-columns"], (:=) encoding), "Encodage classic, bock (Morton) ou bock-columns (par colonnes ; défaut : classic)";
    "--workers", Arg.Set_int workers, "Travailleurs c68MT (défaut : 4)";
    "--segments", Arg.Set_int segments, "Segments c68MT (défaut : 256)";

  "--canonicalization",Arg.Symbol("auto"::Robdds.Quotient.strategies,(:=) canonicalization),"Stratégie canonique";
  "--copies",Arg.Set_int copies,"Nombre de copies (2 ou 3, automatique par défaut)";
  "--width", Arg.Set_int width, "Nombre de colonnes (défaut : 4)";
  "--height", Arg.Set_int height, "Nombre de lignes (défaut : 4)";
  "--align", Arg.Set_int aligned, "Nombre de pions à aligner (défaut : 4)";
  "--gravity", Arg.Set gravity, "Activer la gravité";
  "--c-stats", Arg.Set report_c_stats, "Afficher le nombre d'appels OCaml vers C";
  "--perft", Arg.Set perft, "Profiler l'exploration par pli, sans négamax (réservé à C68)";
  "--profile", Arg.Set profile_c68, "Mesurer les phases et primitives de c68 ou complemented";
  "--profile-c68", Arg.Set profile_c68, "Alias de --profile pour C68";
  "--implementation", Arg.Symbol (["plain"; "complemented"; "table"; "c"; "c64"; "c65"; "c66"; "c67"; "c68"; "c68-noalloc"; "c68mt"], fun value -> implementation := value),
    "plain, complemented, table, c, c64, c65, c66, c67, c68, c68-noalloc ou c68mt (défaut : table)";
]

let () =
  Arg.parse options (fun arg -> raise (Arg.Bad ("Argument inconnu : " ^ arg)))
    "Calcul des plateaux de puissance 4";
  if !width <= 0 || !height <= 0 || !aligned <= 0 || !aligned > max !width !height then begin
    prerr_endline "Dimensions et alignement invalides";
    exit 2
  end;
  if !perft && !implementation <> "c68" then begin
    prerr_endline "L'option --perft nécessite --implementation c68";
    exit 2
  end;
  if !profile_c68 && !implementation <> "c68" && !implementation <> "complemented" then begin
    prerr_endline "L'option --profile nécessite --implementation c68 ou complemented";
    exit 2
  end;
  let module Encoding=(val (match !encoding with
    | "classic" -> (module Connect4.Encoding.Classic : Connect4.Encoding.S)
    | "bock" -> (module Connect4.Encoding.Bock : Connect4.Encoding.S)
    | "bock-columns" -> (module Connect4.Encoding.Bock_columns : Connect4.Encoding.S)
    | _ -> assert false)) in
  if Encoding.requires_gravity && not !gravity then
    (prerr_endline ("L'encodage " ^ !encoding ^ " nécessite --gravity"); exit 2);
  let module Options=struct
    let strategy=if !canonicalization="auto" then Connect4.Canonical.default_strategy else Robdds.Quotient.of_string !canonicalization
    let copies=if !copies=0 then Robdds.Quotient.copies strategy else !copies
  end in
  if (Options.copies<>2 && Options.copies<>3) || (Options.strategy<>Robdds.Quotient.Uncanonicalized && Options.copies<>3) then
    (prerr_endline "Copies incompatibles avec la canonisation";exit 2);
  let module B = (val (match !implementation with
    | "plain" -> (module Robdds.Plain.Make (Encoding.Variable) : Robdds.Intf.S with type var = Connect4.Case.t)
    | "complemented" -> (module Robdds.Complemented.Make (Encoding.Variable) : Robdds.Intf.S with type var = Connect4.Case.t)
    | "table" -> (module Robdds.Table.Make (Encoding.Variable) : Robdds.Intf.S with type var = Connect4.Case.t)
    | ("c" | "c64" | "c65" | "c66" | "c67" | "c68" | "c68-noalloc" | "c68mt") as name ->
        let module Indexed = Encoding.Indexed_with_copies (struct let width = !width let height = !height end)(Options) in
        (match name with
        | "c" -> (module Robdds.C_simple.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c64" -> (module Robdds.C64.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c65" -> (module Robdds.C65.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c66" -> (module Robdds.C66.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c67" -> (module Robdds.C67.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c68" -> (module Robdds.C68.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c68mt" -> (module Robdds.C68MT.Make(struct let workers = !workers let segments = !segments end)(Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | "c68-noalloc" -> (module Robdds.C68_noalloc.Make (Indexed) : Robdds.Intf.S with type var = Connect4.Case.t)
        | _ -> assert false)
    | _ -> assert false)) in
  let module Solver = Connect4.Solver.Make_with_encoding (Encoding)(B)(Options) in
  let c_calls_before = Robdds.C_stats.external_calls () in
  if !profile_c68 then begin
    let report = Solver.profile !gravity !width !height !aligned in
    Format.printf "Profil du solveur %s : temps mural et durées par primitive\n"
      !implementation;
    List.iter (fun phase ->
      Format.printf "\n%s : %.3f s au total\n" phase.Solver.phase phase.Solver.wall_seconds;
      Format.printf "%20s %12s %16s %10s\n" "primitive" "appels" "temps backend" "% phase";
      List.iter (fun primitive ->
        let percent = if phase.Solver.wall_seconds = 0. then 0.
          else 100. *. primitive.Solver.seconds /. phase.Solver.wall_seconds in
        Format.printf "%20s %12Ld %13.6f s %9.1f%%\n"
          primitive.Solver.primitive primitive.Solver.calls primitive.Solver.seconds percent
      ) phase.Solver.primitives
    ) report.Solver.phases;
    let total primitive = List.fold_left (fun (calls, seconds) phase ->
      match List.find_opt (fun stat -> stat.Solver.primitive = primitive) phase.Solver.primitives with
      | None -> calls, seconds
      | Some stat -> Int64.add calls stat.Solver.calls, seconds +. stat.Solver.seconds
    ) (0L, 0.) report.Solver.phases in
    let create_calls, create_seconds = total "and_create_caches" in
    let remove_calls, remove_seconds = total "and_remove_caches" in
    Format.printf "\nCaches AND sur tout le calcul : create %Ld appels / %.6f s ; remove %Ld appels / %.6f s\n"
      create_calls create_seconds remove_calls remove_seconds;
    Format.printf "Les temps par primitive sont inclus dans le temps mural de leur phase.\n";
    Format.printf "and_internal_inclusive cumule les appels and_ avec leur récursion ; and_internal_exclusive retire les appels and_ imbriqués et les recherches findInCacheAnd.\n";
    Format.printf "Le temps findInCacheAnd est inclus dans and_internal_inclusive, mais retiré de and_internal_exclusive.\n";
    Format.printf "Les lignes findInCacheAnd_probes, findInCacheAnd_max_chain et findInCacheAnd_misses affichent des compteurs dans la colonne appels, sans durée.\n";
    Format.printf "Les compteurs OCaml.op_recursive_calls et OCaml.op_cache_lookups permettent de comparer les parcours récursifs.\n";
    Format.printf "Les lignes OCaml quantification/cache sont incluses dans OCaml.remove_variables.\n"
  end else if !perft then begin
    let report = Solver.perft !gravity !width !height !aligned in
    Format.printf "PERFT ROBDD C68 : positions distinctes par pli (transpositions fusionnées)\n";
    Format.printf "Construction des contraintes et transitions : %.3f s\n" report.setup_seconds;
    Format.printf "%5s %20s %24s\n" "pli" "positions accessibles" "temps génération (s)";
    List.iter (fun layer ->
      Format.printf "%5d %20d %24.6f\n" layer.Solver.ply layer.Solver.positions
        layer.Solver.expansion_seconds
    ) report.layers;
    Format.printf "Temps cumulé d'expansion : %.3f s ; négamax non exécuté.\n"
      report.expansion_seconds
  end else begin
    let _, allvars, layers, (won, lost, draw),canonical_stats = Solver.won_with_stats !gravity !width !height !aligned in
    if !report_c_stats then Option.iter(fun (s:Solver.canonical_stats)->
      Format.printf "CANONICAL_STATS {\"relation_seconds\":%.6f,\"raw_transition_seconds\":%.6f,\"transition_seconds\":%.6f,\"expansion_seconds\":%.6f,\"canonical_domain_positions\":%d,\"group_size\":%d}\n"
        s.relation_seconds s.raw_transition_seconds s.transition_seconds s.expansion_seconds s.canonical_domain_positions s.group_size
    ) canonical_stats;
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
       exactement la graine passée à Solver.won, dans cet encodage. *)
    let empty_board = Encoding.empty_assignment in
    if B.fetch empty_board won then
      Format.printf "Résultat depuis la position initiale (plateau vide, premier joueur aux traits) : le premier joueur peut forcer la victoire.\n"
    else if B.fetch empty_board lost then
      Format.printf "Résultat depuis la position initiale (plateau vide, premier joueur aux traits) : le second joueur peut forcer la victoire.\n"
    else if B.fetch empty_board draw then
      Format.printf "Résultat depuis la position initiale (plateau vide, premier joueur aux traits) : la partie est nulle avec un jeu optimal.\n"
    else
      failwith "Le plateau initial n'appartient à aucun résultat du solveur"
  end;
  if !report_c_stats then begin
    Format.printf "BENCH_C_CALLS_TOTAL %d\n" (Robdds.C_stats.external_calls () - c_calls_before);
    let backend = match !implementation with
      | "c68" -> Some Robdds.C_stats.C68
      | "c68-noalloc" -> Some Robdds.C_stats.C68_noalloc
      | _ -> None in
    Option.iter (fun backend ->
      let s = Robdds.C_stats.c68_cache_stats backend in
      Format.printf "BENCH_C68_CACHE {\"new_size\":%Ld,\"old_size\":%Ld,\"hits_new\":%Ld,\"hits_old\":%Ld,\"misses\":%Ld,\"promotions\":%Ld,\"rotations\":%Ld,\"live_nodes\":%Ld}\n"
        s.new_size s.old_size s.hits_new s.hits_old s.misses s.promotions s.rotations s.live_nodes;
      let ae = Robdds.C_stats.c68_and_exists_cache_stats backend in
      let s = ae.cache in
      Format.printf "BENCH_C68_ANDEXISTS_CACHE {\"cache\":{\"new_size\":%Ld,\"old_size\":%Ld,\"hits_new\":%Ld,\"hits_old\":%Ld,\"misses\":%Ld,\"promotions\":%Ld,\"rotations\":%Ld,\"live_nodes\":%Ld},\"variable_set_changes\":%Ld}\n"
        s.new_size s.old_size s.hits_new s.hits_old s.misses s.promotions s.rotations s.live_nodes ae.variable_set_changes
    ) backend;
    if !implementation = "c68mt" then begin
      let s = Robdds.C68MT.stats () in
      Format.printf "BENCH_C68MT {\"workers\":%d,\"segments\":%d,\"memory_bytes\":%Ld,\"peak_bytes\":%Ld,\"tasks\":%Ld,\"collections\":%Ld}\n"
        s.workers (Array.length s.segments) s.memory_bytes s.peak_bytes s.tasks s.collections
    end
  end
