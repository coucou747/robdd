let rec (--) a b = if a > b then [] else a :: ((a + 1) -- b)

module Make_with_options (F : Robdds.Intf.S with type var = Case.t)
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
  let cases plateau color = Array.init sx (fun x ->
    Array.init sy (fun y ->
      let var = Case.make plateau color x y
      in asserttrue var))
  in
  let whites = cases 0 true
  and blacks = cases 0 false
  and allx = 0 -- (sx - 1)
  and ally = 0 -- (sy - 1) in
  let empty = Array.init sx (fun x ->
    Array.init sy (fun y ->
      let varb = Case.make 0 true x y
      and varn = Case.make 0 false x y
      in assertfalse varb &&& assertfalse varn))
  in
  let full = Array.init sx (fun x ->
    Array.init sy (fun y ->
      let varb = Case.make 0 true x y
      and varn = Case.make 0 false x y
      in asserttrue varb ||| asserttrue varn))
  in
  let allcases = List.flatten (List.map (fun x -> List.map (fun y -> x, y) ally) allx) in
  let board_vars board =
    List.append
      (List.map (fun (x, y) -> Case.make board true x y) allcases)
      (List.map (fun (x, y) -> Case.make board false x y) allcases)
  in
  let allvars = board_vars 0 in
  let all_transition_vars = allvars @ board_vars 1 in
  let count_solutions = count allvars in
  let count_transition_solutions = count all_transition_vars in
  let coherent board =
    let case_content = List.map (fun (x, y) ->
      let color1 = Case.make board true x y in
      let color2 = Case.make board false x y in
      not' (asserttrue color1 &&& asserttrue color2)) allcases in
    if gravity then
      let coherent_gravity = List.flatten (List.map (fun x ->
        List.map (fun y ->
          let color1_y = Case.make board true x y in
          let color2_y = Case.make board false x y in
          let y2 = y + 1 in
          let color1_y2 = Case.make board true x y2 in
          let color2_y2 = Case.make board false x y2 in
          not' (assertfalse color1_y &&& assertfalse color2_y &&&
                (asserttrue color1_y2 ||| asserttrue color2_y2))
                 ) (0 -- (sy - 2))) allx)
      in List.append case_content coherent_gravity |> conj
    else case_content |> conj
  in
  let coherent0 = coherent 0 in
  if report_progress then
    Format.printf "Positions cohérentes sur le plateau courant : %d\n%!"
      (count_solutions coherent0);
  let start_aligned_y = 0 -- (sy - aligned) in
  let start_aligned_x = 0 -- (sx - aligned) in
  let won_horizontal color =
    let aligned_x = List.map (fun start_x ->
      start_x -- (start_x + aligned - 1)) start_aligned_x in
    List.map (fun y -> List.map (fun lix ->
      conj (List.map (fun x -> color.(x).(y)) lix)) aligned_x) ally |> List.flatten in
  let won_vertical color =
    let aligned_y = List.map (fun start_y ->
      start_y -- (start_y + aligned - 1)) start_aligned_y in
    List.map (fun x -> List.map (fun liy ->
      conj (List.map (fun y -> color.(x).(y)) liy)) aligned_y) allx |> List.flatten in
  let won_diag1 color =
    List.map (fun x ->
      List.map (fun y ->
        conj (List.map (fun d -> color.(x + d).(y + d)) (0 -- (aligned - 1)))
               ) start_aligned_y
             ) start_aligned_x |> List.flatten in
  let won_diag2 color =
    List.map (fun x ->
      List.map (fun y ->
        conj (List.map (fun d -> color.(x + d).(y + aligned - 1 - d)) (0 -- (aligned - 1)))
               ) start_aligned_y
             ) start_aligned_x |> List.flatten in
  let won color = coherent0 &&& disj ( List.flatten
      [ won_horizontal color; won_vertical color; won_diag1 color; won_diag2 color]) in
  (* [full] signifie « au moins une couleur dans chaque case » et autorise
     donc les cases occupées simultanément par les deux joueurs. Le prédicat
     terminal doit rester dans le domaine des plateaux cohérents. *)
  let prop_full = coherent0 &&& (List.map (fun (x, y) -> full.(x).(y)) allcases |> conj) in
  let won_whites0 = won whites in
  let won_blacks0 = won blacks in
  if report_progress then
    Format.printf "Positions où le premier joueur a déjà gagné : %d\n%!"
      (count_solutions won_whites0);
  let won_whites = won_whites0 &&& not' won_blacks0 in
  let won_blacks = won_blacks0 &&& not' won_whites0 in
  let draw = coherent0 &&& prop_full &&& (not' (won_whites0 ||| won_blacks0)) in
  if report_progress then
    Format.printf "Positions terminales nulles : %d\n%!" (count_solutions draw);
  let ended = prop_full ||| won_whites ||| won_blacks in
  if report_progress then
    Format.printf "Positions terminales (victoire ou nul) : %d\n%!"
      (count_solutions ended);

  let transition_between after_board before_board color =
    let coups = List.map (fun (x, y) ->
      let case0 = Case.make after_board color x y
      and case1 = Case.make before_board color x y
      and case0_o = Case.make after_board (not color) x y
      and case1_o = Case.make before_board (not color) x y
      in (assertfalse case1) :: (asserttrue case0)
      :: (assertfalse case0_o) :: (assertfalse case1_o) ::
      List.flatten (List.map (fun (x', y') ->
        if x' = x && y' = y then [] else
        let case0 = Case.make after_board color x' y'
        and case1 = Case.make before_board color x' y'
        and case0_o = Case.make after_board (not color) x' y'
        and case1_o = Case.make before_board (not color) x' y'
        in [equal_var case0 case1; equal_var case0_o case1_o]) allcases) |> conj) allcases
    in conj [coherent after_board; coherent before_board; disj coups]
  in
  let vars_toremove board = List.map (fun (x, y) ->
    [ Case.make board true x y;
      Case.make board false x y
    ]) allcases |> List.flatten |> VarsSet.from_list in
  let vars_rename_map from to_= List.map (fun (x, y) ->
    [ Case.make from true x y, Case.make to_ true x y;
      Case.make from false x y, Case.make to_ false x y
    ]) allcases |> List.flatten |> VarsMap.from_list in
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
    let module Y=Canonical.Make(F) in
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
  let initial_board = List.map (fun (x, y) -> empty.(x).(y)) allcases |> conj in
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
  let debug t = iter (fun li ->
          let tab = Array.make_matrix sx sy ' ' in
          List.iter (fun ((_, x, y, color, _), b) ->
            if b then tab.(x).(y) <- if color then 'X' else 'O'
                    ) li;
          Array.iter (fun t ->
            Format.printf "@[<h>//";
            Array.iter (fun c -> Format.printf "%c|" c) t;
            Format.printf "\n") tab;
          Format.printf "\n";
             ) allvars t in
  (* Classe les positions non terminales en remontant des feuilles vers la
     racine. [before] calcule les coups qui mènent à chaque résultat adverse :
     un état est gagnant s'il existe un coup menant à une défaite adverse ; il
     est nul s'il peut mener à un nul et qu'aucun coup ne gagne ; sinon il est
     perdant. Les rôles gagnant/perdant s'inversent à chaque pli. *)
  let negamax = function
    | (_, _, won, lost, draw) :: tl ->
        let rev, won, lost, draw, _, _, _ = List.fold_left
            (fun (rev, allwon, alllost, alldraw, nextwon, nextlost, nextdraw) (transition, states, won, lost, draw) ->
              let states_draw = states &&& before transition nextdraw in
              let states_won = states &&& before transition nextwon in
              let states_lost = states &&& before transition nextlost in
              if report_progress then
                Printf.printf "Négamax, couches plus profondes déjà classées — gagnantes : %d, perdantes : %d, nulles : %d\n%!"
                  (count_solutions (expand allwon))
                  (count_solutions (expand alllost))
                  (count_solutions (expand alldraw));
              let states_lost = states_lost &&& not' (states_won ||| states_draw) in
              let states_draw = states_draw &&& not' states_won in
              (not rev,
               alllost ||| states_lost, allwon ||| states_won, alldraw ||| states_draw,
               lost ||| states_lost, won ||| states_won, draw ||| states_draw)
            ) (false, f, f, f, won, lost, draw) tl
        in if rev then lost, won, draw
        else won, lost, draw
    | [] -> assert false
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

module Make(F:Robdds.Intf.S with type var=Case.t)=Make_with_options(F)(struct
  let strategy=Canonical.default_strategy let copies=Robdds.Quotient.copies strategy
end)
