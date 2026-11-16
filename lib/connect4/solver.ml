module Make_with_encoding (Encoding:Encoding.S) (F : Robdds.Intf.S with type var = Case.t)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int end) = struct
  let () = if (O.copies<>2 && O.copies<>3) ||
    (O.strategy<>Robdds.Quotient.Uncanonicalized && O.copies<>3) then
    invalid_arg "La canonisation nécessite trois copies (sinon deux ou trois)"

  type perft_layer = { ply : int; positions : int; expansion_seconds : float }
  type perft_report = { setup_seconds : float; expansion_seconds : float; layers : perft_layer list }
  type primitive_stat = { primitive : string; calls : int64; seconds : float }
  type profile_phase = { phase : string; wall_seconds : float; primitives : primitive_stat list }
  type profile_report = { phases : profile_phase list }
  type canonical_stats={relation_seconds:float;raw_transition_seconds:float;transition_seconds:float;
                        expansion_seconds:float;canonical_domain_positions:int;group_size:int}

  let profile_phase phase wall_seconds before after ocaml_before ocaml_after =
    let backend_primitives = Array.to_list (Array.mapi (fun i name -> {
      primitive = name;
      calls = Int64.sub after.(2 * i) before.(2 * i);
      seconds = Int64.to_float (Int64.sub after.(2 * i + 1) before.(2 * i + 1)) /. 1e9
    }) Robdds.C_stats.c68_profile_operations) in
    let ocaml_primitive name calls_index time_index = {
      primitive = name;
      calls = Int64.sub ocaml_after.(calls_index) ocaml_before.(calls_index);
      seconds = Int64.to_float (Int64.sub ocaml_after.(time_index) ocaml_before.(time_index)) /. 1e9
    } in
    let ocaml_counter name index = {
      primitive = name;
      calls = Int64.sub ocaml_after.(index) ocaml_before.(index);
      seconds = 0.
    } in
    let ocaml_primitives = [
      ocaml_primitive "OCaml.remove_variables" 0 1;
      ocaml_primitive "OCaml.remove_quantified_or" 2 4;
      ocaml_counter "OCaml.op_recursive_calls" 5;
      ocaml_counter "OCaml.op_cache_lookups" 6
    ] in
    { phase; wall_seconds; primitives = backend_primitives @ ocaml_primitives }

  (* Une couche décrit les positions d'un nombre de coups donné. [transition]
     est la relation du joueur qui pourrait jouer depuis ces positions,
     [states] contient les positions non terminales, et les trois derniers
     champs les positions terminales découvertes à ce pli. [won] et [lost]
     sont relatifs au joueur qui vient de jouer pour atteindre ce pli. *)
  type layer = F.t * F.t * F.t * F.t * F.t
  let solve ~compute_outcome ~profile ~report_progress gravity sx sy aligned =
  if profile then begin
    Robdds.C_stats.c68_profile_reset ();
    Robdds.C_stats.ocaml_remove_profile_reset ();
  end;
  let started_at = Unix.gettimeofday () in
  let open F in
  let module E=Encoding.Make(F) in
  let board_vars = Encoding.variables sx sy in
  let allvars=board_vars 0 in
  let count_solutions=count allvars in
  let count_transition_solutions=count (allvars @ board_vars 1) in
  let module R=Rules.Make(Encoding)(F) in
  let coherent0,won_whites0,won_whites,won_blacks,draw,ended,transition_between=
    R.create gravity sx sy aligned in
  if report_progress then begin
    Format.printf "Positions cohérentes sur le plateau courant : %d\n%!" (count_solutions coherent0);
    Format.printf "Positions où le premier joueur a déjà gagné : %d\n%!" (count_solutions won_whites0);
    Format.printf "Positions terminales nulles : %d\n%!" (count_solutions draw);
    Format.printf "Positions terminales (victoire ou nul) : %d\n%!" (count_solutions ended)
  end;
  let vars_toremove board=VarsSet.from_list (board_vars board) in
  let vars_rename_map from to_=VarsMap.from_list (Encoding.renaming sx sy from to_) in
  let vars_rename_map1to0 = vars_rename_map 1 0 in
  let vars_rename_map0to1 = vars_rename_map 0 1 in
  let vars_toremove0 = vars_toremove 0 in
  let vars_toremove1 = vars_toremove 1 in
  (* Préimage d'un ensemble de positions : joindre l'état courant à la
     transition, éliminer ses variables, puis renommer l'état suivant en état
     courant. [ended] empêche de jouer après une victoire ou un nul. *)
  let raw_before transition state =
    not' ended &&&
    rename_variables vars_rename_map1to0
      (and_exists vars_toremove0 state transition) in
  (* Image directe : renommer l'état courant en état suivant, joindre la
     transition, puis éliminer l'ancien état. *)
  let raw_after transition state = and_exists vars_toremove1
      (rename_variables vars_rename_map0to1 state) transition in
  let transition_whites = transition_between 0 1 true
  and transition_blacks = transition_between 0 1 false in
  let module Q=Robdds.Quotient.Make(F) in
  let canonical=O.strategy<>Robdds.Quotient.Uncanonicalized in
  let group_size,context=if not canonical then 1,None else
    let module Y=Canonical.Make_with_encoding(Encoding)(F) in
    let group_size,c=Y.create ~gravity ~width:sx ~height:sy ~variables:board_vars ~domain:coherent0 in
    group_size,Some c in
  let expand value=match context with None->value | Some c->Q.expand c value in
  let restrict value=match context with None->value | Some c->value &&& Q.is_canonical c 0 in
  let arcs=match context with None->None | Some c->Some (Array.init 2 (fun i->
    Q.arc O.strategy ~source:c ~target:c ~relation:(lazy (
      transition_between 1 2 (i=0) &&& rename_variables (vars_rename_map 0 2) (not' ended))))) in
  let arc transition=match arcs with None->assert false | Some a->a.(if equals transition transition_whites then 0 else 1) in
  let before transition state=match context with
    | None->raw_before transition state
    | Some _->restrict (not' ended &&& (arc transition).before state) in
  let after transition state=match context with
    | None->raw_after transition state
    | Some _->(arc transition).after state in
  if report_progress then
    Format.printf "Transitions légales du premier joueur (état courant vers suivant) : %d\n%!"
      (count_transition_solutions transition_whites);
  let initial_board = E.empty sx sy 0 in
  let setup_seconds = Unix.gettimeofday () -. started_at in
  let setup_stats = if profile then Robdds.C_stats.c68_profile_snapshot () else [||] in
  let setup_ocaml_stats = if profile then Robdds.C_stats.ocaml_remove_profile_snapshot () else [||] in
  let layer_times = ref [] in
  (* Explore les positions par nombre de coups. Les positions terminales sont
     sorties de [next] et gardées à part ; seules les positions non terminales
     servent à poursuivre l'exploration. On alterne les transitions à chaque
     pli. Les couches sont ajoutées en tête, donc renvoyées de la plus profonde
     à la position initiale. *)
  let rec allstates ply current current_transition next_transition won_current won_other draw out =
      if report_progress then
        Printf.printf "Exploration du pli %d : %d positions non terminales\n%!"
          ply (count_solutions (expand current));
      let expansion_started = Unix.gettimeofday () in
      let next = after current_transition current in
      let next_and_won_current = next &&& won_current in
      let next_and_won_other = next &&& won_other in
      let next_and_draw = next &&& draw in
      let next = next &&& not' (disj [won_current; won_other; draw]) in
      let out = (next_transition, next, next_and_won_current, next_and_won_other, next_and_draw) :: out in
      let has_more = not (equals next f) in
      layer_times := (ply + 1, Unix.gettimeofday () -. expansion_started) :: !layer_times;
      if not has_more then out
      else allstates (ply + 1) next next_transition current_transition won_other won_current draw out
  in
  let debug value = iter (fun li ->
    let get v=List.assoc v li in
    match Encoding.decode sx sy 0 get with
    | None -> Format.printf "Plateau incohérent\n"
    | Some cells ->
      for y=sy-1 downto 0 do
        for x=0 to sx-1 do Format.printf "%c|" (match cells.(x).(y) with None->' ' | Some true->'X' | Some false->'O') done;
        Format.printf "\n"
      done; Format.printf "\n") allvars value in
  (* Classe les positions non terminales en remontant des feuilles vers la
     racine. [before] calcule les coups qui mènent à chaque résultat adverse :
     un état est gagnant s'il existe un coup menant à une défaite adverse ; il
     est nul s'il peut mener à un nul et qu'aucun coup ne gagne ; sinon il est
     perdant. Les rôles gagnant/perdant s'inversent à chaque pli. *)
  let negamax layers =
    let last_ply=List.length layers-1 in
    let _,_,_,allwon,alllost,alldraw,_ = List.fold_left
      (fun (_nextwon,nextlost,nextdraw,allwon,alllost,alldraw,ply)
           (transition,states,won,lost,draw) ->
        (* Terminal [won] is a win for the previous mover, hence a loss
           for the player to move. Keep this convention at every layer. *)
        let states_won=states &&& before transition nextlost in
        let states_draw=states &&& before transition nextdraw &&& not' states_won in
        let states_lost=states &&& not' (states_won ||| states_draw) in
        let first_won,first_lost=if ply mod 2=0 then states_won,states_lost else states_lost,states_won in
        let allwon=allwon ||| first_won and alllost=alllost ||| first_lost
        and alldraw=alldraw ||| states_draw in
        if report_progress then
          Printf.printf "Négamax, couches plus profondes déjà classées — gagnantes : %d, perdantes : %d, nulles : %d\n%!"
            (count_solutions (expand allwon)) (count_solutions (expand alllost)) (count_solutions (expand alldraw));
        lost ||| states_won,won ||| states_lost,draw ||| states_draw,
        allwon,alllost,alldraw,ply-1)
      (f,f,f,f,f,f,last_ply) layers in
    allwon,alllost,alldraw
  in
  (* La graine est bien la position vide, avec le premier joueur aux traits. *)
  let expansion_started = Unix.gettimeofday () in
  let li = allstates 0 (restrict initial_board) transition_whites transition_blacks won_whites won_blacks draw [(transition_whites, initial_board, f, f, f)]
  in
  let expansion_seconds = Unix.gettimeofday () -. expansion_started in
  let expansion_stats = if profile then Robdds.C_stats.c68_profile_snapshot () else [||] in
  let expansion_ocaml_stats = if profile then Robdds.C_stats.ocaml_remove_profile_snapshot () else [||] in
  let last_ply = List.length li - 1 in
  let perft_layers = if compute_outcome then [] else List.mapi (fun row (_, states, won, lost, draw) ->
    let ply = last_ply - row in
    let positions = count_solutions (expand states) + count_solutions (expand won) +
                    count_solutions (expand lost) + count_solutions (expand draw) in
    let expansion_seconds = match List.assoc_opt ply !layer_times with
      | Some seconds -> seconds
      | None -> 0.
    in { ply; positions; expansion_seconds }) li |> List.rev in
  let negamax_started = Unix.gettimeofday () in
  let outcomes = if compute_outcome then negamax li else f, f, f in
  let negamax_seconds = if compute_outcome then Unix.gettimeofday () -. negamax_started else 0. in
  let negamax_stats = if profile then Robdds.C_stats.c68_profile_snapshot () else [||] in
  let negamax_ocaml_stats = if profile then Robdds.C_stats.ocaml_remove_profile_snapshot () else [||] in
  if profile then Robdds.C_stats.ocaml_remove_profile_stop ();
  let profile_report = if profile then {
    phases = [
      profile_phase "construction" setup_seconds
        (Array.make (Array.length setup_stats) 0L) setup_stats
        (Array.make (Array.length setup_ocaml_stats) 0L) setup_ocaml_stats;
      profile_phase "exploration avant négamax" expansion_seconds
        setup_stats expansion_stats setup_ocaml_stats expansion_ocaml_stats;
      profile_phase "négamax" negamax_seconds
        expansion_stats negamax_stats expansion_ocaml_stats negamax_ocaml_stats
    ]
  } else { phases = [] } in
  let li=List.map (fun (r,s,w,l,d)->r,expand s,expand w,expand l,expand d) li in
  let w,l,d=outcomes in
  let outcomes=expand w,expand l,expand d in
  let canonical_stats=Option.map(fun c->
    {relation_seconds=c.Q.stats.relation_seconds;raw_transition_seconds=c.stats.raw_transition_seconds;
     transition_seconds=c.stats.transition_seconds;expansion_seconds=c.stats.expansion_seconds;
     canonical_domain_positions=count_solutions c.canonical;group_size}) context in
  debug, allvars, li, outcomes,
  { setup_seconds; expansion_seconds; layers = perft_layers }, profile_report,canonical_stats

  let won gravity sx sy aligned =
    let debug, vars, layers, outcomes, _, _,_ =
      solve ~compute_outcome:true ~profile:false ~report_progress:true gravity sx sy aligned in
    debug, vars, layers, outcomes

  let won_with_stats gravity sx sy aligned =
    let debug,vars,layers,outcomes,_,_,stats=
      solve ~compute_outcome:true ~profile:false ~report_progress:true gravity sx sy aligned in
    debug,vars,layers,outcomes,stats

  let perft gravity sx sy aligned =
    let _, _, _, _, report, _,_ =
      solve ~compute_outcome:false ~profile:false ~report_progress:false gravity sx sy aligned in
    report

  let profile gravity sx sy aligned =
    let _, _, _, _, _, report,_ =
      solve ~compute_outcome:true ~profile:true ~report_progress:true gravity sx sy aligned in
    report

end

module Make_with_options = Make_with_encoding(Encoding.Classic)

module Make(F:Robdds.Intf.S with type var=Case.t)=Make_with_options(F)(struct
  let strategy=Canonical.default_strategy let copies=Robdds.Quotient.copies strategy
end)
