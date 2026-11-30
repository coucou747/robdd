module Make_with_symbolic_method (Encoding:Encoding.S) (Backend : Robdds.Intf.S with type var = Case.t)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int val col_tables:bool val symbolic_method:string end) = struct
  module F=Robdds.Monitored_robdd.Make(Backend)
  let alternating=O.symbolic_method="alternating"
  let ()=if not (List.mem O.symbolic_method ["rename";"swap";"alternating"]) then invalid_arg "symbolic_method"
  let ()=if O.symbolic_method<>"rename" && (O.copies<>2 || O.strategy<>Robdds.Quotient.Uncanonicalized) then invalid_arg "Méthode symbolique : deux copies sans canonisation requises"
  let () = if (O.copies<>2 && O.copies<>3) ||
    (O.strategy<>Robdds.Quotient.Uncanonicalized && O.copies<>3) then
    invalid_arg "La canonisation nécessite trois copies (sinon deux ou trois)"

  type perft_layer = { ply : int; positions : int; nodes : int; expansion_seconds : float }
  type perft_report = { setup_seconds : float; expansion_seconds : float; layers : perft_layer list }
  type primitive_stat = { primitive : string; calls : int64; seconds : float }
  type profile_phase = { phase : string; wall_seconds : float; primitives : primitive_stat list }
  type profile_report = { phases : profile_phase list }
  type canonical_stats={relation_seconds:float;raw_transition_seconds:float;transition_seconds:float;
                        expansion_seconds:float;canonical_domain_positions:int;canonical_domain_nodes:int;group_size:int}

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
  type layer = F.t list * F.t * F.t * F.t * F.t
  let solve ?(on_phase=fun _ -> ()) ?(measured=false) ~compute_outcome ~profile ~report_progress gravity sx sy aligned =
  if profile then begin
    Robdds.C_stats.c68_profile_reset ();
    Robdds.C_stats.ocaml_remove_profile_reset ();
  end;
  F.reset ();
  let measured_phases=ref [] in
  let phase_started=ref (Unix.gettimeofday ()) in
  let finish_phase phase =
    let now=Unix.gettimeofday () in
    let primitives=List.map (fun (r:F.stat)->{primitive=r.operation;calls=r.calls;seconds=r.seconds}) (F.snapshot ()) in
    let row={phase;wall_seconds=now -. !phase_started;primitives} in
    measured_phases := row :: !measured_phases;
    if measured then on_phase row;
    F.reset (); phase_started:=Unix.gettimeofday () in
  let started_at = Unix.gettimeofday () in
  let open F in
  let module E=Encoding.Make(F) in
  let board_vars = Encoding.variables sx sy in
  let allvars=board_vars 0 in
  let count_solutions=count allvars in
  let count_transition_solutions=count (allvars @ board_vars 1) in
  let module R=Rules.Make(Encoding)(F) in
  let coherent0,won_whites0,won_whites,won_blacks,draw,ended,transition_between=
    R.create_with_tables ~col_tables:O.col_tables gravity sx sy aligned in
  if report_progress then begin
    Format.printf "Positions cohérentes sur le plateau courant : %d ; %d nœuds\n%!" (count_solutions coherent0) (count_nodes coherent0);
    Format.printf "Positions où le premier joueur a déjà gagné : %d ; %d nœuds\n%!" (count_solutions won_whites0) (count_nodes won_whites0);
    Format.printf "Positions terminales nulles : %d ; %d nœuds\n%!" (count_solutions draw) (count_nodes draw);
    Format.printf "Positions terminales (victoire ou nul) : %d ; %d nœuds\n%!" (count_solutions ended) (count_nodes ended)
  end;
  let vars_toremove board=VarsSet.from_list (board_vars board) in
  let vars_rename_map from to_=VarsMap.from_list (Encoding.renaming sx sy from to_) in
  let vars_rename_map1to0 = vars_rename_map 1 0 in
  let swap_map=VarsMap.from_list (Encoding.renaming sx sy 0 1 @ Encoding.renaming sx sy 1 0) in
  let terminal0=won_whites,won_blacks,draw,ended in
  let terminal1=if alternating then
    let _,_,w,l,d,e,_=R.create_with_tables ~board:1 ~col_tables:O.col_tables gravity sx sy aligned in
    w,l,d,e else terminal0 in
  let terminals=[|terminal0;terminal1|] in
  let vars_toremove0 = vars_toremove 0 in
  let vars_toremove1 = vars_toremove 1 in
  let union_images image = function
    | [] -> f
    | [relation] -> image relation
    | relations ->
        (* Quantify every partition before the grouped union. On the native
           backends disj uses De Morgan and a single multi_and call. *)
        let images=List.map image relations in
        disj images in
  let project_to_current state relations =
    union_images (and_exists_flip vars_toremove0 vars_rename_map1to0 state) relations in
  (* [ended] empêche de jouer après une victoire ou un nul. *)
  let raw_before relations state =
    let predecessors=if O.symbolic_method="swap" then
      swap_adjacent swap_map (union_images (and_exists vars_toremove0 state) relations)
      else project_to_current state relations in
    not' ended &&& predecessors in
  let transitions=[|transition_between 0 1 true; transition_between 0 1 false|] in
  let reverse_transitions=if alternating then Array.map (List.map (swap_adjacent swap_map)) transitions else transitions in
  (* Les relations orientées de 0 vers 1 laissent la projection produire
     directement la prochaine couche dans la copie courante. *)
  let forward_transitions=
    if O.symbolic_method="rename" && O.strategy=Robdds.Quotient.Uncanonicalized then
      [|transition_between 1 0 true; transition_between 1 0 false|]
    else [||] in
  let oriented source player=if source=0 then reverse_transitions.(player) else transitions.(player) in
  (* Layers retain the player index internally; no merged transition is built
     for progress counts, canonical arcs, or the returned partitioned layers. *)
  let transition_whites=0 and transition_blacks=1 in
  let module Q=Robdds.Quotient.Make(F) in
  let canonical=O.strategy<>Robdds.Quotient.Uncanonicalized in
  let group_size,context=if not canonical then 1,None else
    let module Y=Canonical.Make_with_encoding(Encoding)(F) in
    let group_size,c=Y.create ~gravity ~width:sx ~height:sy ~variables:board_vars ~domain:coherent0 in
    group_size,Some c in
  let expand value=match context with None->value | Some c->Q.expand c value in
  let restrict value=match context with None->value | Some c->value &&& Q.is_canonical c 0 in
  let arcs=match context with None->None | Some c->
    let playable=lazy (rename_variables (vars_rename_map 0 2) (not' ended)) in
    Some (Array.init 2 (fun i->
      let relations=lazy (transition_between 1 2 (i=0)) in
      List.mapi (fun column _ ->
        Q.arc O.strategy ~source:c ~target:c ~relation:(lazy (
          List.nth (Lazy.force relations) column &&& Lazy.force playable))) transitions.(i))) in
  let arcs_for player=match arcs with None->assert false | Some a->a.(player) in
  let before transition state=match context with
    | None->if alternating then
        let source=transition mod 2 in
        let _,_,_,ended=terminals.(source) in
        not' ended &&& union_images (and_exists (vars_toremove (1-source)) state) (oriented source transition)
      else raw_before transitions.(transition) state
    | Some _->restrict (not' ended &&& union_images (fun arc -> arc.Q.before state) (arcs_for transition)) in
  let after transition state=match context with
    | None->if alternating then
        let source=transition mod 2 in
        union_images (and_exists (vars_toremove source) state) (oriented source transition)
      else if O.symbolic_method="swap" then
        let state=swap_adjacent swap_map state in
        union_images (and_exists vars_toremove1 state) transitions.(transition)
      else project_to_current state forward_transitions.(transition)
    | Some _->union_images (fun arc -> arc.Q.after state) (arcs_for transition) in
  if report_progress then begin
    if O.col_tables then begin
      Format.printf "Transitions légales du premier joueur : %d relations, une par colonne\n%!" sx;
      List.iteri (fun column relation ->
        Format.printf "  Colonne %d : %d transitions ; %d nœuds\n%!"
          (column+1) (count_transition_solutions relation) (count_nodes relation)) transitions.(transition_whites)
    end else match transitions.(transition_whites) with
      | [relation] -> Format.printf "Transitions légales du premier joueur (état courant vers suivant) : %d ; %d nœuds\n%!"
          (count_transition_solutions relation) (count_nodes relation)
      | _ -> assert false
  end;
  let initial_board = E.empty sx sy 0 in
  let setup_seconds = Unix.gettimeofday () -. started_at in
  let setup_stats = if profile then Robdds.C_stats.c68_profile_snapshot () else [||] in
  let setup_ocaml_stats = if profile then Robdds.C_stats.ocaml_remove_profile_snapshot () else [||] in
  finish_phase "construction";
  let layer_times = ref [] in
  (* Explore les positions par nombre de coups. Les positions terminales sont
     sorties de [next] et gardées à part ; seules les positions non terminales
     servent à poursuivre l'exploration. On alterne les transitions à chaque
     pli. Les couches sont ajoutées en tête, donc renvoyées de la plus profonde
     à la position initiale. *)
  let rec allstates ply current current_transition next_transition won_current won_other draw out =
      if report_progress then
        Printf.printf "Exploration du pli %d : %d positions non terminales ; %d nœuds\n%!"
          ply (count (board_vars (if alternating then ply mod 2 else 0)) (expand current)) (count_nodes (expand current));
      let expansion_started = Unix.gettimeofday () in
      let next = after current_transition current in
      let won_current,won_other,draw=if alternating then
        let w,l,d,_=terminals.((ply+1) mod 2) in
        if current_transition=0 then w,l,d else l,w,d
        else won_current,won_other,draw in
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
    let totals=Array.make 2 (f,f,f) in
    let last_ply=List.length layers-1 in
    let _ = List.fold_left
      (fun (_nextwon,nextlost,nextdraw,ply)
           (transition,states,won,lost,draw) ->
        (* Terminal [won] is a win for the previous mover, hence a loss
           for the player to move. Keep this convention at every layer. *)
        let states_won=states &&& before transition nextlost in
        let states_draw=states &&& before transition nextdraw &&& not' states_won in
        let states_lost=states &&& not' (states_won ||| states_draw) in
        let first_won,first_lost=if ply mod 2=0 then states_won,states_lost else states_lost,states_won in
        let copy=if alternating then ply mod 2 else 0 in
        let aw,al,ad=totals.(copy) in
        totals.(copy)<-(aw ||| first_won,al ||| first_lost,ad ||| states_draw);
        let allwon,alllost,alldraw=totals.(copy) in
        let count_solutions=count (board_vars copy) in
        if report_progress then
          Printf.printf "Négamax, couches plus profondes déjà classées — gagnantes : %d (%d nœuds), perdantes : %d (%d nœuds), nulles : %d (%d nœuds)\n%!"
            (count_solutions (expand allwon)) (count_nodes (expand allwon))
            (count_solutions (expand alllost)) (count_nodes (expand alllost))
            (count_solutions (expand alldraw)) (count_nodes (expand alldraw));
        lost ||| states_won,won ||| states_lost,draw ||| states_draw,
        ply-1)
      (f,f,f,last_ply) layers in
    totals
  in
  (* La graine est bien la position vide, avec le premier joueur aux traits. *)
  let expansion_started = Unix.gettimeofday () in
  let li = allstates 0 (restrict initial_board) transition_whites transition_blacks won_whites won_blacks draw [(transition_whites, initial_board, f, f, f)]
  in
  let expansion_seconds = Unix.gettimeofday () -. expansion_started in
  let expansion_stats = if profile then Robdds.C_stats.c68_profile_snapshot () else [||] in
  let expansion_ocaml_stats = if profile then Robdds.C_stats.ocaml_remove_profile_snapshot () else [||] in
  finish_phase "exploration";
  let last_ply = List.length li - 1 in
  let perft_layers = if compute_outcome then [] else List.mapi (fun row (_, states, won, lost, draw) ->
    let ply = last_ply - row in
    let count_layer=count (board_vars (if alternating then ply mod 2 else 0)) in
    let positions = count_layer (expand states) + count_layer (expand won) +
                    count_layer (expand lost) + count_layer (expand draw) in
    let nodes=count_nodes (disj (List.map expand [states;won;lost;draw])) in
    let expansion_seconds = match List.assoc_opt ply !layer_times with
      | Some seconds -> seconds
      | None -> 0.
    in { ply; positions; nodes; expansion_seconds }) li |> List.rev in
  let negamax_started = Unix.gettimeofday () in
  let outcomes = if compute_outcome then negamax li else Array.make 2 (f,f,f) in
  let negamax_seconds = if compute_outcome then Unix.gettimeofday () -. negamax_started else 0. in
  let negamax_stats = if profile then Robdds.C_stats.c68_profile_snapshot () else [||] in
  let negamax_ocaml_stats = if profile then Robdds.C_stats.ocaml_remove_profile_snapshot () else [||] in
  finish_phase "negamax";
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
  let normalize copy value=expand (if alternating && copy=1 then rename_variables vars_rename_map1to0 value else value) in
  let li=List.map (fun (player,s,w,l,d)->
    let norm=normalize (if alternating then player else 0) in
    transitions.(player),norm s,norm w,norm l,norm d) li in
  let w,l,d=outcomes.(0) and w1,l1,d1=outcomes.(1) in
  let outcomes=if alternating then
    w ||| normalize 1 w1,l ||| normalize 1 l1,d ||| normalize 1 d1 else expand w,expand l,expand d in
  finish_phase "normalisation";
  let profile_report=if measured then {phases=List.rev !measured_phases} else profile_report in
  let canonical_stats=Option.map(fun c->
    let stats=Q.stats c in
    {relation_seconds=stats.relation_seconds;raw_transition_seconds=stats.raw_transition_seconds;
     transition_seconds=stats.transition_seconds;expansion_seconds=stats.expansion_seconds;
     canonical_domain_positions=count_solutions (Q.canonical c);
     canonical_domain_nodes=count_nodes (Q.canonical c);group_size}) context in
  debug, allvars, li, outcomes,
  { setup_seconds; expansion_seconds; layers = perft_layers }, profile_report,canonical_stats

  let benchmark ?(on_phase=fun _ -> ()) gravity sx sy aligned =
    let debug,vars,layers,outcomes,_,report,_ =
      solve ~on_phase ~measured:true ~compute_outcome:true ~profile:false ~report_progress:false gravity sx sy aligned in
    debug,vars,layers,outcomes,report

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

module Make_with_transition_tables (Encoding:Encoding.S) (F:Robdds.Intf.S with type var=Case.t)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int val col_tables:bool end) =
  Make_with_symbolic_method(Encoding)(F)(struct include O let symbolic_method="rename" end)

(* Preserve the historical public layers, whose first field is one ROBDD. *)
module Make_with_encoding (Encoding:Encoding.S) (F:Robdds.Intf.S with type var=Case.t)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int end) = struct
  module Core=Make_with_transition_tables(Encoding)(F)(struct include O let col_tables=false end)
  include (Core : module type of Core with type layer := Core.layer
    and type perft_layer = Core.perft_layer and type perft_report = Core.perft_report
    and type primitive_stat = Core.primitive_stat and type profile_phase = Core.profile_phase
    and type profile_report = Core.profile_report and type canonical_stats = Core.canonical_stats)
  type layer=F.t * F.t * F.t * F.t * F.t
  let single_layers layers=List.map (fun (relations,s,w,l,d) -> match relations with
    | [relation] -> relation,s,w,l,d | _ -> assert false) layers
  let won gravity sx sy aligned =
    let debug,vars,layers,outcomes=Core.won gravity sx sy aligned in
    debug,vars,single_layers layers,outcomes
  let won_with_stats gravity sx sy aligned =
    let debug,vars,layers,outcomes,stats=Core.won_with_stats gravity sx sy aligned in
    debug,vars,single_layers layers,outcomes,stats
end

module Make_with_options = Make_with_encoding(Encoding.Classic)

module Make(F:Robdds.Intf.S with type var=Case.t)=Make_with_options(F)(struct
  let strategy=Canonical.default_strategy let copies=Robdds.Quotient.copies strategy
end)
