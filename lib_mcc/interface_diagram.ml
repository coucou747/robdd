open Interface_plan
include Interface_diagram_types

let solve ?(saturation_budget=300_000) ?(encoding=Auto) ?(probe_round=8) ~check ~memory ~progress plan =
  let last = Array.length plan.widths in
  let empty={id=0;encoding=(-1);level=(-1);edges=[];hash=0}
  and terminal={id=1;encoding=(-1);level=last;edges=[];hash=1} in
  let nodes=Nodes.create 4096 and next_id=ref 2 and peak=ref 0 in
  let generation=ref 0 and next_generation=ref 0 in
  let histogram=Array.make last false in
  (* All classes keep their logical resident levels. An occupied histogram
     coordinate skips as many levels as its multiplicity. Interface keys
     and uncompressed class keys remain plain marking IDs. *)
  let radix=1+Array.fold_left (fun n c->max n (c.after-c.first)) 0 plan.classes in
  let encode label count =
    if label>(max_int-count)/radix then
      Status.fail Status.Unsupported "local marking index exceeds histogram edge capacity";
    label*radix+count in
  let unpack level key =
    if histogram.(level) then key/radix,key mod radix else key,1 in
  let set_histogram class_ enabled =
    Array.fill histogram class_.first (class_.after-class_.first) enabled in
  if encoding=Histograms then Array.iter (fun c->set_histogram c (c.after-c.first>1)) plan.classes;
  let words=memory/(Sys.word_size/8) in
  let operations=ref 0 and expansion_limit=ref None and heartbeat=ref ignore
  and measure_renames=ref false and rename_seconds=ref 0. in
  let tick () =
    incr operations;
    (match !expansion_limit with
     | Some (node_limit,work_limit,deadline) ->
       if !next_id>=node_limit || !operations>=work_limit ||
          (!operations land 4095=0 && Unix.gettimeofday ()>=deadline)
       then raise Saturation_budget
     | _->());
    if !operations land 4095=0 then begin
      check ();
      !heartbeat ();
      if (Gc.quick_stat()).heap_words >= words / 4 * 3 then begin
        Gc.full_major ();
        if (Gc.stat()).live_words >= words / 4 * 3 then
          Status.fail Status.Out_of_memory "interface decision diagram reached the heap budget"
      end
    end in
  let intern_at encoding level edges =
    if edges=[] then empty else begin
      tick ();
      let hash=List.fold_left (fun h (label,child)->(h*65599) lxor (label*31+child.id))
        (level*31+encoding) edges in
      let candidate={id= !next_id;encoding;level;edges;hash} in
      let node=Nodes.merge nodes candidate in
      if node==candidate then incr next_id;
      node
    end in
  let intern level edges=intern_at !generation level edges in
  (* Marking values are interned in one dictionary: the level supplies their
     meaning, while all local relations use the same relative slot indices. *)
  let value_ids=Hashtbl.create 4096 and values=Dynarray.create () in
  let value marking = match Hashtbl.find_opt value_ids marking with
    | Some id -> id
    | None ->
      let id=Dynarray.length values in
      Dynarray.add_last values marking;Hashtbl.add value_ids marking id;id in
  let get = Dynarray.get values in
  let relations=Hashtbl.create 128 in
  let relation effects = match Hashtbl.find_opt relations effects with
    | Some r -> r
    | None ->
      let at_slot,unguarded=List.fold_left (fun (index,rest) firing ->
        match firing.guard with
        | [] -> index,firing::rest
        | (i,_)::_ ->
          Int_map.update i (fun previous -> Some (firing::Option.value ~default:[] previous)) index,rest
      ) (Int_map.empty,[]) effects in
      let r={index=Hashtbl.length relations;effects;
        changes=List.exists (fun firing->firing.delta<>[]) effects;
        at_slot;unguarded;cache=Hashtbl.create 16} in
      Hashtbl.add relations effects r;r in
  let actions=Array.map (List.map (fun action->action.shared,relation action.local)) plan.actions in
  let targets r source = match Hashtbl.find_opt r.cache source with
    | Some result -> result
    | None ->
      tick ();
      let marking=get source in
      let apply acc firing =
        if enabled firing marking then value (update marking firing.delta)::acc else acc in
      let result = List.fold_left (fun acc (i,_) ->
        match Int_map.find_opt i r.at_slot with
        | None -> acc
        | Some effects -> List.fold_left apply acc effects
      ) (List.fold_left apply [] r.unguarded) marking |> List.sort_uniq Int.compare in
      Hashtbl.add r.cache source result;result in
  let union_cache=Hashtbl.create 4096 and diff_cache=Hashtbl.create 4096 in
  let memo cache key f = match Hashtbl.find_opt cache key with
    | Some value -> value
    | None ->
      tick ();
      let value=f() in Hashtbl.add cache key value;value in
  let cache_entries=max 1024 (memory / 8192) in
  let temporary cache key f = match Hashtbl.find_opt cache key with
    | Some value -> value
    | None ->
      if Hashtbl.length cache >= cache_entries then Hashtbl.reset cache;
      memo cache key f in
  let memoization = { memo; temporary } in
  let union = Interface_closure.union ~intern ~memoization ~union_cache in
  let diff = Interface_closure.diff ~diff_cache ~empty ~intern ~memoization in
  let add label branch map =
    if branch.id=0 then map else
      Int_map.update label (function None->Some branch | Some other->Some (union other branch)) map in
  let initial_diagram ()=
    let suffix=Array.fold_right (fun c child->
      let label=value plan.initial.(c.first) in
      if histogram.(c.first) then intern c.first [encode label (c.after-c.first),child]
      else begin
        let tail=ref child in
        for level=c.after-1 downto c.first do tail:=intern level [label,!tail] done;
        !tail
      end
    ) plan.classes terminal in
    intern 0 [value plan.initial.(0),suffix] in
  let initial=initial_diagram () in
  let ends=Array.make last 1 in
  Array.iter (fun c->Array.fill ends c.first (c.after-c.first) c.after) plan.classes;
  (* A path within a class is a sorted multiset. Inserting a value only
     shifts the labels it passes and leaves the next class intact. *)
  let insertion_cache=Hashtbl.create 1024 in
  let insert = Interface_closure.insert ~empty ~insertion_cache ~intern ~memoization in
  let histogram_insertions=Hashtbl.create 1024 in
  let insert_count = Interface_closure.insert_count ~encode ~histogram_insertions ~intern ~radix ~memoization in
  let insert_edge = Interface_closure.insert_edge ~empty ~histogram ~insert ~insert_count in
  let renamed_nodes=Hashtbl.create 1024 and reused_slices=ref 0
  and canonicalized_outputs=ref 0 and skipped_outputs=ref 0 in
  let local_renamings=Hashtbl.create 32 in
  let local_renaming maps = memo local_renamings maps (fun ()->
    let index=Hashtbl.length local_renamings in
    let local_by_level=Array.make last None in
    Array.iteri (fun i class_->
      let slots=maps.(i) in
      if not(Array.for_all2 (=) slots (Array.init (Array.length slots) Fun.id)) then begin
        let cache=Hashtbl.create 128 in
        let local label=memo cache label (fun ()->value (rename_arcs slots (get label))) in
        Array.fill local_by_level class_.first (class_.after-class_.first) (Some local)
      end
    ) plan.classes;
    let rec rename node =
      if node.id<=1 then node else
        temporary renamed_nodes (index,node.id) (fun ()->
          match local_by_level.(node.level) with
          | None->intern node.level (List.map (fun (label,child)->label,rename child) node.edges)
          | Some local->
            List.fold_left (fun result (label,child)->
              let label,count=unpack node.level label in
              union result (insert_edge ends.(node.level) (local label) count (rename child))
            ) empty node.edges) in
    if Array.for_all Option.is_none local_by_level then Fun.id else
      fun node->
        if not !measure_renames then rename node else
          let start=Unix.gettimeofday () in
          let result=rename node in
          rename_seconds:= !rename_seconds+.(Unix.gettimeofday ()-.start);
          result) in
  let renamings=if plan.resources<>[] then [] else List.map (fun map->
    let shared_cache=Hashtbl.create 128 in
    let shared label=memo shared_cache label (fun ()->value (rename_arcs map.shared_slots (get label))) in
    shared,local_renaming (Array.map (fun c->map.local_slots.(c.first)) plan.classes)
  ) plan.renamings in
  let identity n=Array.init n Fun.id in
  let copy_columns into columns order =
    Array.iteri (fun source target->
      if source<>target then
        Array.iter2 (fun p q->into.(p)<-q) columns.(source) columns.(target)
    ) order in
  let transport orders =
    let maps=Array.map (fun c->
      let slots=identity plan.widths.(c.first) in
      List.iter (fun (family,order)->copy_columns slots family.columns.(c.first) order) orders;
      slots
    ) plan.classes in
    local_renaming maps in
  let column_values shared family =
    Array.map (Array.map (fun p->Petri.Arcs.weight p shared)) family.columns.(0) in
  let canonical_cache=Hashtbl.create 128 in
  let canonical label = memo canonical_cache label (fun ()->
    let marking=get label in
    let orders=List.filter_map (fun family->
      let columns=column_values marking family in
      let sorted=Array.init (Array.length columns) Fun.id in
      Array.stable_sort (fun a b->compare columns.(a) columns.(b)) sorted;
      let order=identity (Array.length sorted) in
      Array.iteri (fun next old->order.(old)<-next) sorted;
      if Array.for_all2 (=) order (identity (Array.length order)) then None
      else Some (family,order)
    ) plan.resources in
    if orders=[] then label,Fun.id else begin
      let shared=identity plan.widths.(0) in
      List.iter (fun (family,order)->copy_columns shared family.columns.(0) order) orders;
      value (rename_arcs shared marking),transport orders
    end) in
  let stabilizers=Hashtbl.create 64 in
  let stabilizer label= memo stabilizers label (fun ()->
    let marking=get label in
    List.concat_map (fun family->
      let columns=column_values marking family in
      List.init (Array.length columns-1) Fun.id |> List.filter_map (fun i->
        if columns.(i)<>columns.(i+1) then None else
          let order=Array.init (Array.length columns) (fun j->if i=j then i+1 else if i+1=j then i else j) in
          Some (transport [family,order]))
    ) plan.resources) in
  let interface_weight =
    let max_size=List.fold_left (fun n family->max n (Array.length family.columns.(0))) 0 plan.resources in
    let factorial=Array.make (max_size+1) Z.one in
    for i=1 to max_size do factorial.(i)<-Z.mul factorial.(i-1) (Z.of_int i) done;
    let weights=Hashtbl.create 64 in
    fun label->memo weights label (fun ()->
      let marking=get label in
      List.fold_left (fun weight family->
        let columns=column_values marking family in
        let rec denominator i run total =
          if i=Array.length columns then Z.mul total factorial.(run)
          else if columns.(i)=columns.(i-1) then denominator (i+1) (run+1) total
          else denominator (i+1) 1 (Z.mul total factorial.(run)) in
        Z.mul weight (Z.divexact factorial.(Array.length columns) (denominator 1 1 Z.one))
      ) Z.one plan.resources) in
  (* Every frontier and reached set is invariant under the certified
     renamings. Evaluate one slice per interface orbit and transport its
     result into the other slices. Stabilizers stay in the local diagram. *)
  let by_interface = Interface_closure.by_interface ~add ~canonical ~canonicalized_outputs ~diff ~empty ~intern ~plan ~renamings ~reused_slices ~stabilizer ~tick ~union in
  let local_actions=Array.map (List.filter (fun (shared,r)->shared.delta=[] && r.changes)) actions in
  let shared_actions=Array.map (List.filter (fun (shared,_)->shared.delta<>[])) actions in
  (* Index distinct interface guards by one required nonzero slot. At a
     fixed marking, actions with the same delta have the same destination,
     so their local relations can be grouped before evaluating any slice. *)
  let action_guards=Hashtbl.create 128 in
  let index_actions level row=
    List.iter(fun (shared,r)->
      check ();
      if shared.delta<>[] || (level<>0 && r.changes) then begin
        let previous=Option.value ~default:[] (Hashtbl.find_opt action_guards shared.guard) in
        Hashtbl.replace action_guards shared.guard ((level,shared.delta,r)::previous)
      end)row in
  index_actions 0 shared_actions.(0);
  Array.iter(fun class_->index_actions class_.first actions.(class_.first))plan.classes;
  let guards=Hashtbl.to_seq action_guards |> List.of_seq |> List.sort compare |> Array.of_list in
  let guard_slots=Array.make plan.widths.(0) [] and unguarded=ref [] in
  Array.iteri(fun id (guard,_)->match guard with
    | []->unguarded:=id::!unguarded
    | (slot,needed)::_ ->guard_slots.(slot)<-(needed,id)::guard_slots.(slot))guards;
  let classes_by_level=Array.make last None in
  Array.iter(fun class_->classes_by_level.(class_.first)<-Some class_)plan.classes;
  let action_profiles=Hashtbl.create 32 and action_profiles_built=ref 0 and action_profiles_reused=ref 0 in
  let image_actions = Interface_closure.image_actions ~action_profiles ~action_profiles_built ~action_profiles_reused
    ~classes_by_level ~guard_slots ~guards ~relation ~tick ~unguarded in
  let closure_costs=Array.init last (fun _->{searches=0;markings=0;elapsed=0.}) in
  let active_closure=ref None in
  let closure_profile = Interface_closure.closure_profile ~active_closure ~closure_costs ~plan in
  let local_closures=Hashtbl.create 16 in
  let closure = Interface_closure.closure ~active_closure ~closure_costs ~local_closures ~memoization ~targets ~tick in
  let profiles=Hashtbl.create 16 and shared_profiles=Hashtbl.create 128 in
  let saturate = Interface_closure.saturate ~by_interface ~closure ~empty ~ends ~get ~insert_edge ~intern ~last
    ~local_actions ~memoization ~plan ~profiles ~shared_profiles  ~terminal ~union ~unpack in
  let image = Interface_closure.image ~add ~by_interface ~column_values ~empty ~encode ~get ~histogram ~image_actions
    ~insert ~insert_count ~intern ~memoization ~plan ~skipped_outputs ~targets  ~tick ~union ~unpack ~value in
  (* Collapse runs in the source tuple DAG without enumerating its paths.
     Temporary tails remain in the source encoding until recursively copied. *)
  let convert_class class_ source_epoch =
    let cache=Hashtbl.create 128 in
    let to_histogram=histogram.(class_.first) in
    let rec visit node =
      if node.id<=1 then node else memo cache node.id (fun ()->
        let level=node.level in
        if level<class_.first || level>=class_.after then
          intern level (List.map (fun (key,child)->key,visit child) node.edges)
        else if to_histogram then begin
            let rec runs label count tail =
              if tail.level=class_.after then [encode label count,visit tail]
              else match tail.edges with
                | (head,child)::rest when head=label ->
                  let longer=runs label (count+1) child in
                  if rest=[] then longer else
                    (encode label count,visit (intern_at source_epoch tail.level rest))::longer
                | _ -> [encode label count,visit tail] in
            intern level (List.concat_map (fun (label,child)->runs label 1 child) node.edges)
        end else begin
          (* Histograms that differ only by a multiplicity can share the
             first tuple edge. Merge their suffixes once at that edge. *)
          List.fold_left (fun edges (key,child)->
            let label=key/radix and count=key mod radix in
            let tail=ref (visit child) in
            for position=level+count-1 downto level+1 do
              tail:=intern position [label,!tail]
            done;
            add label !tail edges
          ) Int_map.empty node.edges |> Int_map.bindings |> intern level
        end) in
    visit in
  let started=ref 0 and phase=ref "" and fallback=ref None and trials=ref [] in
  let histogram_classes () =
    Array.to_list plan.classes |> List.filter_map (fun c->
      if histogram.(c.first) then Some (c.after-c.first) else None) in
  let checkpoint ?(sample_peak=false) frontier name =
    phase:=name;
    let markings=List.length frontier.edges and last_sample=ref 0. in
    let report ()=
      let now=Unix.gettimeofday () in
      if now-. !last_sample>=10. then begin
        last_sample:=now;
        progress {round= !started;phase= !phase;peak_interned_nodes= !peak;nodes_allocated= !next_id-2;
          frontier_interface_markings=markings;interned_values=Dynarray.length values;
          reused_interface_slices= !reused_slices;canonicalized_interface_outputs= !canonicalized_outputs;
          skipped_symmetric_outputs= !skipped_outputs;
          saturation_fallback= !fallback;histogram_classes=histogram_classes ();
          encoding_trials=List.rev !trials;local_closures=closure_profile ();
          action_profiles_built= !action_profiles_built;action_profiles_reused= !action_profiles_reused}
      end in
    if sample_peak then peak:=max !peak (Nodes.count nodes);
    heartbeat:=report;
    report () in
  let forget_temporary () =
    Hashtbl.clear union_cache;
    Hashtbl.clear diff_cache;
    Hashtbl.clear insertion_cache;
    Hashtbl.clear histogram_insertions;
    Hashtbl.clear renamed_nodes in
  let bounded ~nodes ~work ~deadline run =
    expansion_limit:=Some (!next_id+nodes,!operations+work,deadline);
    Fun.protect ~finally:(fun ()->expansion_limit:=None) run in
  let saturated ?(deadline=infinity) run =
    let budget=max 0 (min saturation_budget (max 1 (memory / 1024))) in
    bounded ~nodes:budget ~work:(8*budget) ~deadline run in
  let probes=if encoding<>Auto then [] else
    Array.to_list plan.classes |> List.filter (fun c->c.after-c.first>=8)
    |> List.sort (fun a b->Int.compare (b.after-b.first) (a.after-a.first))
    |> List.filteri (fun i _->i<4)
    |> List.map (fun class_->{class_;last_sample=None;samples=0}) in
  let previous_step=ref None in
  let probe_due probe =
    probe.samples<5 && !started>=probe_round &&
    match probe.last_sample with
    | None->true
    | Some (round,baseline)->
      let age= !started-round in
      age>=16 ||
      (age>=4 && Option.fold ~none:false ~some:(fun step->
        step.bytes>=max 1_000_000. (8.*.baseline.bytes) ||
        step.nodes>=max 5_000 (8*baseline.nodes)
      ) !previous_step) in
  let measure ?(renames=false) run =
    let before=Unix.gettimeofday () and nodes= !next_id and work= !operations
    and bytes=Gc.allocated_bytes () and renamed= !rename_seconds in
    measure_renames:=renames;
    let result=Fun.protect ~finally:(fun ()->measure_renames:=false) run in
    result,{seconds=Unix.gettimeofday ()-.before;nodes= !next_id-nodes;work= !operations-work;
      bytes=Gc.allocated_bytes ()-.bytes;renaming= !rename_seconds-.renamed} in
  let sample_json (sample:image_sample)=`Assoc [
    "seconds",`Float sample.seconds;"nodes_allocated",`Int sample.nodes;
    "bytes_allocated",`Float sample.bytes;"renaming_seconds",`Float sample.renaming] in
  let better ~baseline ~candidate =
    if max baseline.seconds candidate.seconds<0.05 then
      (* Sub-50ms trials are sensitive to GC and scheduling jitter. *)
      candidate.bytes<=0.9*.baseline.bytes && candidate.nodes<=baseline.nodes*3/2+1
    else
      (candidate.seconds<=0.9*.baseline.seconds && candidate.bytes<=1.15*.baseline.bytes) ||
      (candidate.seconds<=1.1*.baseline.seconds && candidate.bytes<=0.8*.baseline.bytes) in
  let encoding_name histogram=if histogram then "histogram" else "tuple" in
  let counters ()= !reused_slices,!canonicalized_outputs,!skipped_outputs in
  let restore_counters (reused,canonicalized,skipped) =
    reused_slices:=reused;canonicalized_outputs:=canonicalized;skipped_outputs:=skipped in
  let rec close ~local_steps reached frontier =
    check ();
    incr started;
    let step ?(report=true) reached frontier =
      if report then
        checkpoint ~sample_peak:(!started<=4 || !started mod 8=0) frontier
          (if local_steps then "single_step_image" else "saturated_image");
      let entries=diff (image ~local_steps ~reached frontier) reached in
      let next=if local_steps || entries.id=0 then entries else begin
        if report then checkpoint entries "local_closure";
        diff (saturate entries) reached
      end in
      union reached next,next in
    let run step=if local_steps then step () else saturated step in
    let (reached,next),sample=match List.find_opt probe_due probes with
      | Some probe->
        let class_=probe.class_ in
        let source_histogram=histogram.(class_.first) in
        checkpoint ~sample_peak:true frontier "encoding_probe";
        let original_counters=counters () in
        let ((_,next),baseline) as original=run (fun ()->
          measure ~renames:true (fun ()->step ~report:false reached frontier)) in
        if next.id=0 then original else begin
          probe.samples<-probe.samples+1;
          let baseline_counters=counters () and source_epoch= !generation in
          restore_counters original_counters;
          forget_temporary ();
          incr next_generation;
          generation:= !next_generation;
          set_histogram class_ (not source_histogram);
          let conversion_seconds=ref 0. in
          let limited=ref None in
          let trial=
            try
              let begin_probe=Unix.gettimeofday () in
              Some (bounded
                ~nodes:(min 1_500_000 (max 20_000 (4*baseline.nodes)))
                ~work:(min 12_000_000 (max 160_000 (4*baseline.work)))
                ~deadline:(begin_probe+.min 20. (max 1. (3.*.baseline.seconds)))
                (fun ()->
                  let convert=convert_class class_ source_epoch in
                  let reached,frontier=Fun.protect
                    ~finally:(fun ()->conversion_seconds:=Unix.gettimeofday ()-.begin_probe)
                    (fun ()->convert reached,convert frontier) in
                  measure ~renames:true (fun ()->step ~report:false reached frontier)))
            with
            | Saturation_budget->limited:=Some "probe_budget";None
            | Status.Error(Status.Out_of_memory,_)->limited:=Some "probe_memory";None in
          let switch=match trial with
            | None->false
            | Some(_,candidate)->better ~baseline ~candidate in
          let candidate=match trial with None->`Null | Some(_,stats)->sample_json stats in
          trials:=`Assoc["round",`Int !started;"class_size",`Int(class_.after-class_.first);
            "class_start",`Int class_.first;
            "baseline",`String(encoding_name source_histogram);
            "selected",`String(encoding_name (source_histogram<>switch));
            "tuple",(if source_histogram then candidate else sample_json baseline);
            "histogram",(if source_histogram then sample_json baseline else candidate);
            "reason",(match !limited with Some reason->`String reason
                      | None->`String (if switch then "better_image" else "keep_baseline"));
            "conversion_seconds",`Float !conversion_seconds]::!trials;
          forget_temporary ();
          let chosen=if switch then Option.get trial else begin
            generation:=source_epoch;
            set_histogram class_ source_histogram;
            restore_counters baseline_counters;
            if !limited=Some "probe_memory" then Gc.full_major ();
            original
          end in
          probe.last_sample<-Some(!started,snd chosen);
          chosen
        end
      | None when probes<>[]->run (fun ()->measure (fun ()->step reached frontier))
      | None->run (fun ()->step reached frontier),{seconds=0.;nodes=0;work=0;bytes=0.;renaming=0.} in
    previous_step:=Some sample;
    forget_temporary ();
    if next.id=0 then reached else close ~local_steps reached next in
  let reached=
    if Array.for_all ((=) []) shared_actions then begin
      checkpoint ~sample_peak:true initial "local_closure";
      started:=1;
      saturate initial
    end else
      try
        checkpoint ~sample_peak:true initial "initial_local_closure";
        let seed=saturated ~deadline:(Unix.gettimeofday()+.60.) (fun ()->saturate initial) in
        close ~local_steps:false seed seed
      with Saturation_budget->
        (* The speculative traversal may have materialized a very broad
           frontier. Restart from the small seed without local expansion. *)
        fallback:=Some !phase;
        started:=0;
        previous_step:=None;
        List.iter (fun probe->probe.last_sample<-None) probes;
        forget_temporary ();
        Gc.full_major ();
        let initial=if !generation=initial.encoding then initial else initial_diagram () in
        close ~local_steps:true initial initial in
  forget_temporary ();
  let binomials=Hashtbl.create 128 in
  checkpoint reached "weighted_count";
  let choose n k =
    if k=0 || k=n then Z.one else
      memo binomials (n,k) (fun ()->
        let result=ref Z.one in
        for i=1 to min k (n-k) do
          result:=Z.divexact (Z.mul !result (Z.of_int (n-i+1))) (Z.of_int i)
        done;
        !result) in
  (* At a change of value, choose which remaining labelled residents had
     the preceding value. The product of these choices is the orbit size. *)
  let counter accepts =
    let counts=Hashtbl.create 128 in
    let rec count previous run node =
      if node.id=0 then Z.zero else if node.id=1 then Z.one
      else memo counts (node.id,previous,run) (fun ()->
        let after=ends.(node.level) in
        List.fold_left (fun n (key,child)->
          let label,multiplicity=unpack node.level key in
          if not(accepts node.level label) then n else
            let coefficient,run=
              if histogram.(node.level) then choose (after-node.level) multiplicity,0
              else if label=previous then Z.one,run+1
              else choose (after-node.level+run) run,1 in
            let tail=if child.level=after then count (-1) 0 child else count label run child in
            Z.add n (Z.mul coefficient tail)
        ) Z.zero node.edges) in
    count (-1) 0 in
  let count_states=counter (fun _ _->true) in
  let deadlock_counters=Hashtbl.create 16 in
  let count_deadlocks label suffix =
    let marking=get label in
    let active row=List.filter_map (fun (firing,r)->if enabled firing marking then Some r else None) row in
    if active actions.(0)<>[] then Z.zero else
      let rows=Array.map (fun c->active actions.(c.first)) plan.classes in
      let key=Array.map (List.map (fun r->r.index)) rows |> Array.to_list in
      let count=memo deadlock_counters key (fun ()->
        let accepts=Array.make last (fun _->true) in
        Array.iteri (fun i class_->
          let cache=Hashtbl.create 64 in
          let inactive local=memo cache local (fun ()->
            let marking=get local in
            not (List.exists (fun relation->
              relation.unguarded<>[] || List.exists (fun (slot,_) ->
                match Int_map.find_opt slot relation.at_slot with
                | None->false
                | Some firings->List.exists (fun firing->enabled firing marking) firings
              ) marking
            ) rows.(i))) in
          Array.fill accepts class_.first (class_.after-class_.first) inactive
        ) plan.classes;
        counter (fun level local->accepts.(level) local)) in
      count suffix in
  let states,deadlocks=List.fold_left (fun (states,deadlocks) (label,suffix)->
    let weight=interface_weight label in
    Z.add states (Z.mul weight (count_states suffix)),
    Z.add deadlocks (Z.mul weight (count_deadlocks label suffix))
  ) (Z.zero,Z.zero) reached.edges in
  check ();
  (* Count physical DAG nodes separately from the weighted counting cache. *)
  let visited=Hashtbl.create 128 in
  let rec visit node =
    if node.id>1 && not(Hashtbl.mem visited node.id) then begin
      tick ();
      Hashtbl.add visited node.id ();
      List.iter (fun (_,child)->visit child) node.edges
    end in
  visit reached;
  {states;deadlocks;rounds= !started;nodes=Hashtbl.length visited;
   peak_interned_nodes=max !peak (Nodes.count nodes);reused_interface_slices= !reused_slices;
   canonicalized_interface_outputs= !canonicalized_outputs;skipped_symmetric_outputs= !skipped_outputs;
   saturation_fallback= !fallback;histogram_classes=histogram_classes ();encoding_trials=List.rev !trials;
   local_closures=closure_profile ();
   action_profiles_built= !action_profiles_built;action_profiles_reused= !action_profiles_reused}
