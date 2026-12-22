open Status

let replace_pt_variant path =
 let needle="-PT-" and replacement="-COL-" in
 let n=String.length path and m=String.length needle in
 let rec replace i acc found =
   if i>=n then if found then Some(String.concat "" (List.rev acc)) else None
   else if i+m<=n && String.sub path i m=needle then
     replace (i+m) (replacement::acc) true
   else replace (i+1) (String.make 1 path.[i]::acc) found in
 replace 0 [] false

let equivalence_marker path marker =
 try
   let channel=open_in_bin (Filename.concat (Filename.dirname path) marker) in
   Fun.protect ~finally:(fun()->close_in_noerr channel)
     (fun()->String.trim (input_line channel)="TRUE")
 with Sys_error _ | End_of_file -> false

let paired_colored_model path =
 match replace_pt_variant path with
 | Some colored when Sys.file_exists colored && equivalence_marker path "equiv_col" -> Some colored
 | _->None

let catalogue_equivalence path colored =
 if not(equivalence_marker colored "equiv_pt") then None else
 try
   let root=Unix.realpath "data_mcc" in
   let entries=Catalogue.load ~path:(Filename.concat root "catalogue.json") () in
   let lookup path kind =
     let absolute=Unix.realpath path in
     List.find_opt(fun (entry:Catalogue.instance)->
       entry.kind=kind && Filename.concat root entry.model_path=absolute)entries in
   match lookup path Catalogue.PT,lookup colored Catalogue.Colored with
   | Some pt,Some col when pt.edition=col.edition && pt.provenance=col.provenance
       && pt.sha256=Hash.sha path && col.sha256=Hash.sha colored ->
     Some(`Assoc["kind",`String "official_colored_equivalent";
       "pt_sha256",`String pt.sha256;"colored_sha256",`String col.sha256])
   | _->None
 with Unix.Unix_error _ | Sys_error _ | Error(Invalid_input,_) -> None
let sha=Hash.sha
exception Adaptive_error of Status.t * string * Yojson.Safe.t
let initial_floors net (config:Config.t) =
 Array.map(fun (place:Petri.place)->Z.max config.bound place.initial)net.Petri.places

let restartable_profile (profile:Config.t) plan =
 profile.bounds="certified" && not profile.diagnostics &&
 profile.exam="StateSpace" && profile.strategy="block-delta" &&
 Config.local_relation profile &&
 Z.leq (Symbolic.required_variables plan) Config.symbolic_variable_limit

let selection_restart_schema = function
 | Auto_strategy.Symbolic_plan(profile,plan,_)
 | Auto_strategy.Symmetric_plan(profile,plan,_,_,_,None) when restartable_profile profile plan->
   Symbolic.restart_schema profile plan
 | _->None

let reserve_restart_selection ~check ?previous selected =
 let reserve profile plan rebuild =
   if not(restartable_profile profile plan) then selected else
   match Symbolic.reserve_restart_plan ~check ?previous profile plan with
   | None->selected
   | Some plan->rebuild plan in
 match selected with
 | Auto_strategy.Symbolic_plan(profile,plan,reason)->
   reserve profile plan (fun plan->Auto_strategy.Symbolic_plan(profile,plan,reason))
 | Auto_strategy.Symmetric_plan(profile,plan,reason,net,symmetry,None)->
   reserve profile plan (fun plan->Auto_strategy.Symmetric_plan(profile,plan,reason,net,symmetry,None))
 | _->selected

let align_restart_selection ~check schema selected =
 let align profile plan rebuild =
   if not(restartable_profile profile plan) then selected,false else
   match Symbolic.restart_schema profile plan with
   | Some next when Option.is_some(Symbolic.restart_mapping schema next)->selected,false
   | _->match Symbolic.align_restart_plan ~check schema profile plan with
     | None->selected,false
     | Some plan->rebuild plan,true in
 match selected with
 | Auto_strategy.Symbolic_plan(profile,plan,reason)->
   align profile plan (fun plan->Auto_strategy.Symbolic_plan(profile,plan,reason))
 | Auto_strategy.Symmetric_plan(profile,plan,reason,net,symmetry,None)->
   align profile plan (fun plan->Auto_strategy.Symmetric_plan(profile,plan,reason,net,symmetry,None))
 | _->selected,false

let deadlock_trace transitions markings =
 `Assoc["transitions",`List(List.map(fun id->`String id)transitions);
   "markings",`List(List.map(fun marking->
     `List(Array.to_list(Array.map(fun n->`String(Z.to_string n))marking)))markings)]

let initial_onesafe_eligible (config:Config.t) =
 config.exam="OneSafe" && config.bounds="certified" && not config.diagnostics
 && (config.auto_strat || config.strategy<>"explicit")

let pt_initial_unsafe_place ~check net =
 Array.find_map(fun (place:Petri.place)->
   check();
   if Z.gt place.initial Z.one then Some(place.id,place.initial) else None)net.Petri.places

let transfer_stable_marking ~check (net:Petri.t) =
 let exception Other_effect in
 let count=Array.length net.places in
 let outgoing=Array.make count [] in
 try
   Array.iter(fun (tr:Petri.transition)->
     check();
     if tr.delta<>[] then
       match tr.pre,tr.post with
       | [src,a],[dst,b] when src<>dst && Z.equal a Z.one && Z.equal b Z.one->
         outgoing.(src)<-(dst,tr.id)::outgoing.(src)
       | _->raise Other_effect)net.transitions;
   let positive=Array.map(fun (p:Petri.place)->Z.sign p.initial>0)net.places in
   let reachable=Array.copy positive and pending=Queue.create () in
   let arrived=Array.make count None and departed=Array.make count None in
   Array.iteri(fun p marked->
     if marked then begin
       Queue.add p pending;
       match outgoing.(p) with (_,id)::_->departed.(p)<-Some id | []->()
     end)positive;
   while not(Queue.is_empty pending)do
     check();
     let src=Queue.take pending in
     List.iter(fun (dst,id)->
       if arrived.(dst)=None && (not positive.(dst) || outgoing.(dst)=[]) then
         arrived.(dst)<-Some(src,id);
       if not reachable.(dst) then begin
         reachable.(dst)<-true;
         Queue.add dst pending
       end)outgoing.(src)
   done;
   (* Each path of unit transfers can move one token without changing the
      intermediate counts. A marked sink can only gain from another source. *)
   let stable=Array.find_mapi(fun p (place:Petri.place)->
     if arrived.(p)=None && departed.(p)=None then Some place.id else None)net.places in
   let proof=match stable with
     | Some id->["stable_place",`String id]
     | None->
       let witnesses=Array.to_list(Array.mapi(fun p (place:Petri.place)->
         match departed.(p),arrived.(p) with
         | Some id,_->`Assoc["place",`String place.id;"departure",`String id]
         | None,Some(src,id)->`Assoc["place",`String place.id;
             "from",`String net.places.(src).id;"arrival",`String id]
         | None,None->assert false)net.places) in
       ["witnesses",`List witnesses] in
   Some(Option.is_some stable,`Assoc(("kind",`String "stable_marking_unit_transfers")::proof))
 with Other_effect->None

let stable_marking_proof_result ~start ~parsed
    ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
    (implementation,answer,proof) =
 progress ~details:["proof",proof] "properties" (Some implementation);
 let verdict="StableMarking",`Bool answer in
 Progress.verdict verdict;
 let finished=Unix.gettimeofday() in
 `Assoc["implementation",`String implementation;"states",`Null;
   "deadlocks",`Null;"nodes",`Null;"variables",`Int 0;
   "verdicts",`Assoc[verdict];
   "reachability_complete",`Bool false;"proof",proof;
   "trace",`Null;
   "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;
     "solve",`Float 0.;"properties",`Float(finished-.parsed);"count_exact",`Float 0.]]

let initial_unsafe_kind="initial_unsafe_marking"
let initial_unsafe_proof (place,tokens) =
 `Assoc["kind",`String initial_unsafe_kind;"place",`String place;"tokens",`String(Z.to_string tokens)]

let initial_unsafe_choice config =
 `Assoc["reason",`String initial_unsafe_kind;"implementation",`String "initial_marking";
        "variables",`Null;"options",Config.to_json config]

let initial_unsafe_result ~start ~parsed ~check
    ~(progress : ?details:(string * Yojson.Safe.t) list -> string -> string option -> unit)
    (config:Config.t) witness =
 check();
 let proof=initial_unsafe_proof witness in
 let automatic=if config.auto_strat then begin
   let choice=initial_unsafe_choice config in
   let history=`List[choice] in
   Progress.write "auto-strategy-history.json" history;
   ["auto_strategy",choice;"auto_strategy_history",history]
 end else [] in
 progress ~details:(("proof",proof)::automatic) "properties" (Some initial_unsafe_kind);
 let finished=Unix.gettimeofday() in
 `Assoc(automatic @ [
   "implementation",`String "initial_marking";"states",`Null;"deadlocks",`Null;
   "nodes",`Null;"variables",`Null;"trace",`Null;"bound_history",`List[];
   "verdicts",`Assoc["OneSafe",`Bool false];"reachability_complete",`Bool false;"proof",proof;
   "timings",`Assoc["parse",`Float(parsed-.start);"prepare",`Float 0.;"solve",`Float 0.;
     "properties",`Float(finished-.parsed);"count_exact",`Float 0.]])

let native_phase (before:Robdds.C68MT.statistics) (after:Robdds.C68MT.statistics) : Yojson.Safe.t =
 let i64 n=`Intlit(Int64.to_string n) in
 let segments get stats=Array.fold_left(fun n segment->Int64.add n(get segment))0L stats.Robdds.C68MT.segments in
 let difference get=Int64.sub(get after)(get before) |> i64 in
 let caches=Array.to_list(Array.mapi(fun index name->
   let sum get stats=segments(fun (segment:Robdds.C68MT.segment_stats)->get segment.caches.(index))stats in
   name,`Assoc["hits",difference(sum(fun(c:Robdds.C68MT.cache_stats)->Int64.add c.hits_new c.hits_old));
    "misses",difference(sum(fun(c:Robdds.C68MT.cache_stats)->c.misses));
    "evictions",difference(sum(fun(c:Robdds.C68MT.cache_stats)->c.evictions))]) [|"and";"and_exists";"polarity_flip";"and_exists_flip";"and_exists_assign"|]) in
 let contexts=Array.to_list(Array.mapi(fun i name->
   let context stats=stats.Robdds.C68MT.context_stats.(i) in
   let measure get=difference(fun stats->get (context stats)) in
   name,`Assoc["comparisons",measure(fun c->c.comparisons);
    "changes",measure(fun c->c.changes);"cleared_entries",measure(fun c->c.cleared_entries);
    "clear_ns",measure(fun c->c.clear_ns);
    "capacity",i64 (context after).capacity;"count",i64 (context after).count;
    "bytes",i64 (context after).bytes;"replacements",measure(fun c->c.replacements);
    "refused",measure(fun c->c.refused)]) [|"and_exists";"polarity_flip";"and_exists_flip";"and_exists_assign"|]) in
 let work get stats=Array.fold_left(fun n (w:Robdds.C68MT.worker_stats)->Int64.add n(get w.activity.work))(get stats.Robdds.C68MT.caller_activity.work)stats.worker_stats in
 `Assoc["operations",difference(fun s->s.Robdds.C68MT.operations);
  "nodes_created",difference(segments(fun(s:Robdds.C68MT.segment_stats)->s.insertions));
  "live_nodes_start",i64 before.live_nodes;"live_nodes_end",i64 after.live_nodes;
  "collections",difference(fun s->s.Robdds.C68MT.collections);"gc_ns",difference(fun s->s.Robdds.C68MT.gc_ns);
  "projection_variants",`Assoc[
    "batch_calls",difference(fun s->s.Robdds.C68MT.batch_calls);
    "batch_sources",difference(fun s->s.Robdds.C68MT.batch_sources);
    "assign_calls",difference(fun s->s.Robdds.C68MT.assign_calls);
    "assign_except_calls",difference(fun s->s.Robdds.C68MT.assign_except_calls);
    "rename_calls",difference(fun s->s.Robdds.C68MT.rename_calls);
    "bounded_flip_calls",difference(fun s->s.Robdds.C68MT.bounded_flip_calls)];
  "caches",`Assoc caches;"cache_contexts",`Assoc contexts;"detailed_metrics_enabled",`Bool after.metrics_enabled;
  "internal_and_calls",(if after.metrics_enabled then difference(work(fun(w:Robdds.C68MT.work_stats)->w.and_calls)) else `Null);
  "internal_and_exists_calls",(if after.metrics_enabled then difference(work(fun(w:Robdds.C68MT.work_stats)->w.and_exists_calls)) else `Null)]
let initial_reachability_witnesses ~check ~timeout ~on_result net witness formulas =
 let concrete=Property.concrete_predicate net in
 let pending=ref(List.filter_map(fun (p:Property.t)->
   check();
   Option.map(fun (goal,answer)->p.id,concrete goal,answer)(witness p.formula))formulas) in
 let observe marking firing =
   pending:=List.filter(fun (id,holds,answer)->
     check();
     if holds marking then begin on_result id answer firing;false end else true) !pending in
 let initial=Petri.initial net in
 observe initial None;
 let exception Probe_finished in
 let deadline=Unix.gettimeofday()+.timeout in
 let next=Array.copy initial in
 try Array.iter(fun (tr:Petri.transition)->
   if !pending=[] || Unix.gettimeofday()>=deadline then raise Probe_finished;
   check();
   if tr.delta<>[] && Petri.enabled tr initial then begin
     List.iter(fun (place,delta)->next.(place)<-Z.add initial.(place) delta)tr.delta;
     observe next (Some tr.id);
     List.iter(fun (place,_)->next.(place)<-initial.(place))tr.delta
   end)net.transitions
 with Probe_finished->()

