open Symbolic_layout

module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  open Symbolic_arithmetic.Make(B)
  let compile_reduced ?(check=(fun()->())) ?(progress=(fun _->())) ?profile_events
      ?event_indices
      ~automatic ~constraints ~probe_and ~backend ~defer_relations reduction (layout:Layout.t) timings (net:Petri.t) (config:Config.t) =
    let groups=Reduction.groups reduction in
    let bounds=Reduction.bounds reduction in
    let counters=Reduction.counters reduction in
    let invariant_bounds=Reduction.invariant_bounds reduction in
    let overflow_certificates=Hashtbl.create 128 in
    let removed_overflow_terms=ref 0 in
    let impossible_overflow=
      let sums=Reduction.marking_sums reduction in
      if not automatic || sums=[] then fun _ _ _->false else
      let limits=Array.mapi(fun p known->if known then Some bounds.(p) else None)invariant_bounds in
      let impossible=Marking_facts.guard_checker ~check ~limits sums in
      fun guard place limit->
        let demand=Marking_facts.merge_guards guard [place,Z.max Z.zero (Z.succ limit)] in
        let excluded=match Hashtbl.find_opt overflow_certificates demand with
          | Some excluded->excluded
          | None->
            let excluded=impossible demand in
            Hashtbl.add overflow_certificates demand excluded;
            excluded in
        if excluded then incr removed_overflow_terms;
        excluded in
    let disabled_transitions=Reduction.disabled_transitions reduction in
    let representatives=Reduction.transition_representative reduction in
    if automatic then
      Progress.write "structural-pruning.json" (`Assoc[
        "state_variables",`String(Z.to_string layout.state);
        "positive_marking_sums",`Int(List.length (Reduction.marking_sums reduction));
        "retained_guard_places",`List(List.rev_map(fun p->`String net.places.(p).id)
          (Reduction.retained_guards reduction));
        "transitions",`Int(Array.length net.transitions);
        "disabled_transitions",`Int(Array.fold_left(fun n disabled->if disabled then n+1 else n)0 disabled_transitions);
        "exploration_transitions",`Int(Array.fold_left ( + ) 0
          (Array.mapi(fun i representative->if i=representative && not disabled_transitions.(i)
            then 1 else 0)representatives))]);
    let preparation_timings=ref timings and last=ref(Unix.gettimeofday()) in
    let mark name=let now=Unix.gettimeofday() in preparation_timings:=(name,now-. !last)::!preparation_timings;last:=now in
    let active_event=ref None and completed_events=ref 0 in
    let event_timings=Hashtbl.create 8 in
    let next_event_report=ref 0. in
    let report_event index id stage =
      let now=Unix.gettimeofday() in
      if now>= !next_event_report then begin
        next_event_report:=now+.2.;
        progress (Printf.sprintf "events %d/%d %s %s" (index+1)
          (Array.length net.transitions) id stage)
      end in
    let event_sample step details =
      match profile_events,!active_event with
      | Some emit,Some(index,id)->
        let timings=Hashtbl.fold(fun name (calls,seconds) acc->
          (name,`Assoc["calls",`Int calls;"seconds",`Float seconds])::acc)event_timings [] in
        let native=if backend<>Config.C68mt then [] else
          let stats=Robdds.C68MT.stats() in
          ["native_memory_bytes",`Int(Int64.to_int stats.memory_bytes);
           "native_peak_bytes",`Int(Int64.to_int stats.peak_bytes);
           "native_memory_limit_bytes",`Int(Int64.to_int stats.memory_limit);
           "native_live_nodes",`Int(Int64.to_int stats.live_nodes);
           "native_operations",`Int(Int64.to_int stats.operations);
           "native_tasks",`Int(Int64.to_int stats.tasks);
           "native_gc_ns",`Int(Int64.to_int stats.gc_ns);
           "native_reclaimed_bytes",`Int(Int64.to_int stats.reclaimed_bytes);
           "native_refused_reservations",`Int(Int64.to_int stats.refused_reservations)] in
        emit step (["event_index",`Int index;"transition",`String id;
                    "completed_events",`Int !completed_events;"timings",`Assoc timings] @ native @ details)
      | _->() in
    let time_event step f=match profile_events with
      | None->
        Option.iter(fun (index,id)->report_event index id step) !active_event;
        f ()
      | Some _->
        let started=Unix.gettimeofday() in
        event_sample step [];
        let value=f () in
        let calls,seconds=Option.value ~default:(0,0.)(Hashtbl.find_opt event_timings step) in
        Hashtbl.replace event_timings step (calls+1,seconds+.(Unix.gettimeofday()-.started));
        value in
    check_capacity backend " after reductions and local update planning" layout.required;
    progress "fields";
    let interleaved=Some(state_positions config layout) in
    let stable=Layout.frame ?interleaved layout ~changed:[] in
    let n=Array.length net.places in
    let group_of_place=Layout.groups_by_place n groups in
    let fields=Array.make n {current=[||];next=[||];slot=None} in
    let now=Array.make n (Deferred.of_value [||]) and stored=Array.make n [||]
    and domains=ref [] and code_domains=ref [] in
    let is_counter=Array.make n false in
    let binary={config with encoding="binary"} in
    let max_code g=Z.of_int(Array.length g.Reduction.places-(if g.exact then 1 else 0)) in
    let counter_bound i=Reduction.counter_bound counters.(i) bounds.(i) in
    let group_bits g variables=match g.Reduction.kind with
      | Reduction.Counter->
        let bound=counter_bound g.places.(0) in
        let bits=if Z.equal bound Z.zero then [|f|]
          else if config.encoding="binary" then Array.map asserttrue variables
          else Array.init(Z.numbits bound)(fun bit->
            any(Array.to_list(Array.mapi(fun n v->if Z.testbit(Z.of_int n)bit then asserttrue v else f)variables))) in
        [|bits|]
      | Reduction.Exclusive->
        Array.mapi(fun slot _->[|value binary variables (Z.of_int(slot+(if g.exact then 0 else 1)))|])g.places in
    let group_domain g variables bits=match g.Reduction.kind with
      | Reduction.Exclusive->le variables (max_code g)
      | Reduction.Counter->
        let bound=counter_bound g.places.(0) in
        if config.encoding="one-hot" && Array.length variables>0 then
          any(List.init(Array.length variables)(fun j->value config variables (Z.of_int j)))
        else bits_le bits.(0) bound in
    Array.iteri(fun i constant->Option.iter(fun v->
      now.(i)<-defer(fun ()->constant_bits(max 1(Z.numbits v))v))constant)(Reduction.constants reduction);
    let local=Config.local_relation config in
    Array.iteri(fun gi g->
      check();
      let current=stable.source.(gi) in
      let field={current;next=stable.target.(gi);slot=None} in
      let bits=group_bits g current in
      Array.iteri(fun j i->
        fields.(i)<-field;
        stored.(i)<-bits.(j);
        is_counter.(i)<-g.Reduction.kind=Reduction.Counter;
        let counter=counters.(i) in
        now.(i)<-defer(fun ()->if is_counter.(i) && not(Z.equal counter.step Z.one) then
          let width=max 1(Z.numbits bounds.(i)) in
          add_bits width (multiply_bits width bits.(j) counter.step) (constant_bits width counter.residue) f
        else bits.(j))
      )g.Reduction.places;
      let factor=defer(fun ()->group_domain g current bits) in
      domains:=factor::!domains;
      if g.kind=Reduction.Exclusive then code_domains:=factor::!code_domains
    )groups;
    (* Affine terms only refer to stored places. Expand binary and one-hot
       counters in their physical variables and exclusive places in their
       code predicates. Negative weights use complemented predicates. *)
    let comparison ?place equation =
      let (constant,terms,denominator as numerator)=Petri_reduction.Equations.numerator equation in
      let numeric=defer(fun ()->affine_numerator bounds now numerator) in
      let weight_sample step details=
        (* This expansion is OCaml work between native ROBDD calls. Native
           deadlines cannot interrupt it, so honor the caller's local probe
           deadline at every affine term and bit as well. *)
        check();
        match profile_events with
        | Some _->event_sample step details
        | None->Option.iter(fun (index,id)->
            let place=Option.value ~default:"equation" place in
            report_event index id (step^" "^place)) !active_event in
      let weights=defer(fun ()->
        let offset=ref constant and weighted=ref [] in
        let add rank predicate weight =
          if Z.sign weight<0 then begin
            offset:=Z.add !offset weight;
            weighted:=(rank,not' predicate,Z.neg weight)::!weighted
          end else if Z.sign weight>0 then weighted:=(rank,predicate,weight)::!weighted in
        List.iteri(fun term_index (i,coefficient)->
          weight_sample "affine_weights_term_start"
            ["term_index",`Int term_index;"place",`String net.places.(i).id];
          let variables=fields.(i).current in
          if is_counter.(i) then begin
            let counter=counters.(i) in
            offset:=Z.add !offset (Z.mul coefficient counter.residue);
            let scale=Z.mul coefficient counter.step in
            Array.iteri(fun bit variable->
              weight_sample "affine_weights_bit_start"
                ["term_index",`Int term_index;"place",`String net.places.(i).id;"bit",`Int bit];
              let weight=if config.encoding="one-hot" then Z.mul scale (Z.of_int bit)
                else Z.shift_left scale bit in
              add variable (asserttrue variable) weight;
              weight_sample "affine_weights_bit_done"
                ["term_index",`Int term_index;"place",`String net.places.(i).id;"bit",`Int bit]
            )variables
          end else
            let rank=Array.fold_left max 0 variables in
            add rank stored.(i).(0) coefficient;
          weight_sample "affine_weights_term_done"
            ["term_index",`Int term_index;"place",`String net.places.(i).id]
        )terms;
        let ordered=Array.of_list !weighted in
        Array.stable_sort(fun (a,_,_) (b,_,_)->V.compare a b)ordered;
        !offset,Array.map(fun (_,predicate,weight)->predicate,weight)ordered
      ) in
      let comparisons=Hashtbl.create 8 in
      let le limit=match Hashtbl.find_opt comparisons limit with
        | Some result->result
        | None->
          let details=defer(fun ()->["terms",`Int(List.length terms);"limit",`String(Z.to_string limit);
                            "place",(match place with None->`Null | Some id->`String id)]) in
          let affine_sample step more=match profile_events with
            | Some _->event_sample step (more @ Deferred.force details)
            | None->Option.iter(fun (index,id)->
                let place=Option.value ~default:"equation" place in
                report_event index id (step^" "^place)) !active_event in
          affine_sample "affine_weights" [];
          let offset,weights=Deferred.force weights in
          let bits=["weighted_bits",`Int(Array.length weights)] in
          affine_sample "affine_direct" bits;
          let last_sample=ref 0. in
          let report thresholds=
            let now=Unix.gettimeofday() in
            if now-. !last_sample>=5. then begin
              last_sample:=now;
              affine_sample "affine_direct" (("thresholds",`Int thresholds)::bits)
            end in
          let result=match weighted_le ~report ~check weights (Z.sub limit offset) with
            | Some direct->direct
            | None->
              affine_sample "affine_numeric_fallback" bits;
              let bits,nonnegative=Deferred.force numeric in
              affine_sample "affine_numeric_compare" ["numeric_bits",`Int(Array.length bits)];
              signed_le bits nonnegative limit in
          Hashtbl.add comparisons limit result;
          result in
      le,numeric,denominator in
    let reconstructed=Array.make n None in
    let implied_bounds=Reduction.implied_bounds reduction in
    let token_support=Array.map(fun field->Array.to_list field.current)fields in
    List.iter(fun(i,equation)->
      check();
      let le,numeric,denominator=comparison ~place:net.places.(i).id equation in
      let divided=defer(fun ()->let bits,_=Deferred.force numeric in divide_bits bits denominator) in
      now.(i)<-defer(fun ()->fst (Deferred.force divided));
      let place_le limit=le (Z.mul limit denominator) in
      reconstructed.(i)<-Some place_le;
      domains:=defer(fun ()->
        let in_range=not' (le Z.minus_one) &&& place_le bounds.(i) in
        if Z.equal denominator Z.one then in_range
        else in_range &&& snd (Deferred.force divided)
      )::!domains;
      token_support.(i)<-List.concat_map(fun (j,_)->token_support.(j))equation.Petri_reduction.Equations.terms
    )(Reduction.equations reduction);
    List.iter(fun equation->
      check();
      let le,_,_=comparison equation in
      domains:=defer(fun ()->not' (le Z.minus_one) &&& le Z.zero)::!domains
    )(Reduction.residual reduction);
    Array.iteri(fun i bits->if not is_counter.(i) && Option.is_none reconstructed.(i) then
      domains:=defer(fun ()->bits_le (Deferred.force bits) bounds.(i))::!domains)now;
    let place_le i limit=
      if Z.sign limit<0 then f
      else if Z.geq limit bounds.(i) then t
      else match reconstructed.(i) with
        | Some compare->compare limit
        | None when is_counter.(i)->bits_le stored.(i)(Reduction.counter_at_most counters.(i) limit)
        | None->bits_le (Deferred.force now.(i))limit in
    let unique xs=List.sort_uniq Int.compare xs in
    (* A learned predicate must hold at every reachable marking. Only embed
       it into a local relation if this introduces no new read variables. *)
    let initial_marking=defer(fun ()->Petri.initial net) in
    let rejections=Hashtbl.create 8 in
    let reject reason =
      let count=Option.value ~default:0 (Hashtbl.find_opt rejections reason) in
      Hashtbl.replace rejections reason (count+1) in
    let exception Constraint_budget of string in
    let node_limit=4096 in
    let preparation_deadline=Unix.gettimeofday()+.min 2. (config.timeout*.0.05) in
    let admitted=List.filter_map(fun constraint_->
      check();
      let until=min preparation_deadline (Unix.gettimeofday()+.0.15) in
      let operations=ref 0 in
      let budget () =
        check();
        if Unix.gettimeofday()>=until || !operations>=8192 then
          raise (Constraint_budget "encoding_work") in
      let conjoin a b =
        budget();incr operations;
        match probe_and a b with
        | None->raise (Constraint_budget "encoding_work")
        | Some result->
          if count_nodes result>node_limit then raise (Constraint_budget "encoding_nodes");
          result in
      let rec holds = function
        | At_most(limit,terms)->
          let marking=Deferred.force initial_marking in
          Z.leq (List.fold_left(fun n (p,w)->Z.add n (Z.mul marking.(p) w))Z.zero terms) limit
        | All fs->List.for_all holds fs
        | Any fs->List.exists holds fs
        | Not f->not(holds f) in
      let rec support acc = function
        | At_most(_,terms)->List.fold_left(fun acc (p,_)->
            budget();List.rev_append token_support.(p) acc)acc terms
        | All fs | Any fs->List.fold_left support acc fs
        | Not f->support acc f in
      let disjoin a b=not'(conjoin (not' a) (not' b)) in
      let rec compile constraint_ =
        budget();
        match constraint_ with
        | At_most(limit,[i,w]) when Z.equal w Z.one->
          if Z.geq limit bounds.(i) then t else bits_le ~conjoin (Deferred.force now.(i)) limit
        | At_most(limit,[i,w]) when Z.equal w Z.minus_one->
          let upper=Z.pred(Z.neg limit) in
          if Z.geq upper bounds.(i) then f else not'(bits_le ~conjoin (Deferred.force now.(i)) upper)
        | At_most(limit,terms)->
          let magnitude=List.fold_left(fun n (p,w)->Z.add n (Z.mul bounds.(p) (Z.abs w)))
            (Z.abs limit)terms in
          if Z.numbits magnitude>8192/max 1 (List.length terms) then
            raise (Constraint_budget "arithmetic_work");
          let bits,nonnegative=affine_numerator ~conjoin bounds now (Z.neg limit,terms,Z.one) in
          signed_le ~conjoin bits nonnegative Z.zero
        | All fs->List.fold_left(fun acc f->conjoin acc (compile f))t fs
        | Any fs->List.fold_left(fun acc f->disjoin acc (compile f))f fs
        | Not f->not'(compile f) in
      try
        let support=unique(support [] constraint_) in
        if not(holds constraint_) then Status.fail Internal_error "certified predicate excludes the initial marking";
        let predicate=compile constraint_ in
        let nodes=count_nodes predicate in
        if nodes>node_limit then raise (Constraint_budget "encoding_nodes");
        if equals predicate t then (reject "tautology";None) else Some(support,predicate,nodes)
      with Constraint_budget reason->reject reason;None
    )constraints
    |>List.sort (fun (_,_,a) (_,_,b)->Int.compare a b) in
    let by_variable=Hashtbl.create 32 in
    List.iter(fun (support,predicate,_)->match support with
      | []->()
      | first::_->
        let previous=Option.value ~default:[] (Hashtbl.find_opt by_variable first) in
        Hashtbl.replace by_variable first ((support,predicate)::previous))admitted;
    let constrained_events=ref 0 and pruned_events=ref 0 in
    let guard_nodes_before=ref 0 and guard_nodes_after=ref 0 in
    let guard_budget=ref 2048 in
    mark "fields";progress "domain";
    let phase=
      if automatic && config.encoding="binary" &&
        List.mem config.exam ["LTLCardinality";"LTLFireability"] &&
        Array.for_all2 (||) (Reduction.certified reduction) invariant_bounds
      then Phase_domain.detect ~check net reduction else None in
    let relaxed_domain=automatic && config.encoding="binary" &&
      List.mem config.exam ["LTLCardinality";"LTLFireability"] &&
      Array.for_all2 (||) (Reduction.certified reduction) invariant_bounds &&
      (Option.is_some phase ||
       List.exists(fun (_,eq)->Reduction.dense_domain_equation eq)(Reduction.equations reduction)) in
    (* The relaxed universe is used only for a product starting at the true
       initial marking. Certified bounds ensure that every transition out of
       a reachable state, including its enabledness, is still represented
       exactly. Extra bit patterns cannot become reachable. *)
    let phase_factor (phase:Phase_domain.t) =
      let group=groups.(phase.group) in
      let bits=stable.source.(phase.group) in
      let masks=Array.map(List.filter(fun p->is_counter.(p) && Array.length fields.(p).current>0))phase.zeros in
      let restrictions=Array.fold_left(fun n xs->n+List.length xs)0 masks in
      if restrictions=0 || restrictions>1024 then t else
      let parts=Array.mapi(fun i places->
        if i=0 && group.exact then f else
        let code=Z.of_int(i-(if group.exact then 1 else 0)) in
        value {config with encoding="binary"} bits code &&&
          all(List.map(fun p->place_le p Z.zero)places))masks in
      let rec join i root =
        if i=Array.length parts then root else begin
          check();
          let joined=root ||| parts.(i) in
          if count_nodes joined>50_000 then t else join (i+1) joined
        end in
      join 0 f in
    let domain=defer(fun ()->
      let base=if relaxed_domain then all(List.map Deferred.force !code_domains) &&&
          Option.fold ~none:t ~some:phase_factor phase
        else all(List.map Deferred.force !domains) in
      if admitted=[] then base else begin
        let before=count_nodes base in
        let limit=before+node_limit in
        let until=Unix.gettimeofday()+.min 2. (config.timeout*.0.05) in
        let accepted=ref 0 and skipped=ref 0 in
        let result=List.fold_left(fun domain (_,factor,_)->
          check();
          match if Unix.gettimeofday()<until then probe_and domain factor else None with
          | Some joined when count_nodes joined<=limit->incr accepted;joined
          | _->incr skipped;domain)base admitted in
        Progress.write "certified-domain-application.json" (`Assoc[
          "before_nodes",`Int before;"after_nodes",`Int(count_nodes result);
          "applied",`Int !accepted;"budget_skipped",`Int !skipped]);
        result
      end) in
    mark "domain";progress "initial";
    let initial=all(Array.to_list(Array.map(fun g->
      let first=g.Reduction.places.(0) in
      match g.kind with
      | Reduction.Counter->
        if Array.length fields.(first).current=0 then t
        else value config fields.(first).current
          (Reduction.counter_value counters.(first) net.places.(first).initial)
      | Reduction.Exclusive->
        let slot=Array.find_index(fun i->Z.sign net.places.(i).initial>0)g.places in
        let code=match slot with None->0 | Some i->i+(if g.exact then 0 else 1) in
        value {config with encoding="binary"} fields.(first).current (Z.of_int code)
    )groups)) in
    mark "initial";progress "events";
    let vars=Array.to_list fields |> List.concat_map(fun fld->Array.to_list fld.current) |> List.sort_uniq Int.compare in
    let phase_disabled=ref 0 in
    let event_indices=Option.value ~default:(Array.init(Array.length net.transitions)Fun.id) event_indices in
    let events=Array.map(fun ti->check();
      let tr=net.transitions.(ti) in
      active_event:=Some(ti,tr.id);
      report_event ti tr.id "begin";
      let empty_pre=Option.fold ~none:false ~some:(fun (p:Phase_domain.t)->
        match p.sources.(ti) with
        | None->false
        | Some src->List.exists(fun (place,_)->List.mem place p.zeros.(src))tr.pre)phase in
      if empty_pre then incr phase_disabled;
      if disabled_transitions.(ti) || empty_pre then
        {provenance=[tr.id];update=Local_relation(paired_transfer []);assignment_key=None;same_write_union=false;read_support=[];write_set=[];relation=Deferred.of_value f;guard=f;overflow=f;affected=[];level=0;id=tr.id}
      else begin
      let predicates=time_event "guard_predicates" (fun()->
        List.map(fun (i,pre)->not'(place_le i (Z.pred pre)))tr.pre) in
      let read_support=List.concat_map(fun i->
        if Option.is_some reconstructed.(i) && (invariant_bounds.(i) || implied_bounds.(i)) &&
           Z.sign(Petri.pre tr i)=0 then []
        else token_support.(i))(Petri.Arcs.touched tr) |> unique in
      let guard=time_event "guard_conjunction" (fun()->
        let guard=all predicates in
        if !guard_budget=0 || admitted=[] || equals guard f then guard else
        let restrict guard (support,predicate) =
          if !guard_budget=0 || equals guard f ||
             not(List.for_all(fun v->List.mem v read_support)support) then guard
          else begin
            decr guard_budget;
            let before=count_nodes guard in
            match probe_and guard predicate with
            | None->reject "guard_work";guard
            | Some restricted->
              let after=count_nodes restricted in
              if after>before then (reject "guard_growth";guard)
              else if equals guard restricted then guard
              else begin
                guard_nodes_before:= !guard_nodes_before+before;
                guard_nodes_after:= !guard_nodes_after+after;
                restricted
              end
          end in
        let constrained=List.fold_left(fun guard variable->
          match Hashtbl.find_opt by_variable variable with
          | None->guard | Some candidates->List.fold_left restrict guard candidates)guard read_support in
        if not(equals constrained guard) then begin
          incr constrained_events;
          if equals constrained f then incr pruned_events
        end;
        constrained) in
      let changed=layout.affected.(ti) in
      let assignments=layout.assignments.(ti) in
      let relational=if layout.compact then Layout.relational_groups assignments else changed in
      let affected=List.concat_map(fun gi->Array.to_list groups.(gi).places)changed in
      let overflow=time_event "overflow" (fun()->guard &&& any(List.filter_map(fun (i,delta)->
        if Z.sign delta<=0 || invariant_bounds.(i) || implied_bounds.(i) then None else
        let limit=Z.sub bounds.(i)delta in
        if impossible_overflow tr.pre i limit then None
        else Some(not'(place_le i limit)))tr.delta)) in
      let update,assignment_key,write_set,relation=time_event "update_relation" (fun()->
        let key=List.filter_map(fun (gi,assignment)->Option.map(fun value->gi,value)assignment)assignments in
        let assigned_values ()=
          let bindings=List.concat_map(fun (gi,assignment)->match assignment with
            | Layout.Values values->List.map(fun (i,n)->fields.(i).current,value config fields.(i).current n)values
            | Layout.Code code->let current=stable.source.(gi) in [current,value binary current code]
          )key in
          List.concat_map(fun (vars,_)->Array.to_list vars)bindings |> unique,all(List.map snd bindings) in
        if layout.compact && relational=[] then begin
          let write_set,assigned=assigned_values() in
          Simple{condition=guard &&& not' overflow;overwritten=write_set;assigned},
          Some(Fixed key),write_set,Deferred.of_value f
        end else begin
          let frame=if layout.shared_temporaries then Layout.frame ?interleaved layout ~changed:relational else stable in
          let pairs=List.concat_map(fun gi->pair_bits frame.source.(gi) frame.target.(gi))relational in
          let movement=if layout.shared_temporaries then begin
            let from_stable bits=Array.to_list(Array.map2 pair_bits stable.source bits) |> List.concat in
            transfer ~source_map:(from_stable frame.source) ~target_map:(from_stable frame.target) pairs
          end else paired_transfer pairs in
          let write_set=List.concat_map(fun gi->Array.to_list stable.source.(gi))changed in
          (* The guard and overflow checks preserve the reconstructed places.
             Each stored field has its own domain and update on the scratch bits. *)
          let relation=defer(fun ()->
            let constraints=List.map(fun gi->
              check();
              let g=groups.(gi) in
              let variables=frame.target.(gi) in
              let bits=group_bits g variables in
              let source=if layout.shared_temporaries then group_bits g frame.source.(gi)
                else Array.map(fun i->stored.(i))g.places in
              let updates=Array.to_list(Array.mapi(fun j i->
                let next=bits.(j) in
                let delta=Petri.delta tr i in
                let delta=if is_counter.(i) then Reduction.counter_delta counters.(i) delta else delta in
                let expected=add_bits (Array.length next) source.(j)(constant_bits (Array.length next) delta)f in
                let matches=all(Array.to_list(Array.map2 eq expected next)) in
                if is_counter.(i) then matches else matches &&& bits_le next bounds.(i)
              )g.places) in
              all(group_domain g variables bits::updates)
            )relational in
            let relation=all constraints in
            if local then relation else guard &&& not' overflow &&& relation) in
          if not defer_relations && representatives.(ti)=ti then ignore(Deferred.force relation);
          let update,assignment_key=match key with
            | []->Local_relation movement,None
            | _->
              let overwritten,assigned=assigned_values() in
              let project_source=List.fold_left(fun mask v->
                  VarsSet.add (Option.value ~default:v (VarsMap.find_opt v movement.enter_source)) mask)
                  movement.source overwritten in
              (* The deferred local relation depends only on the moving
                 fields and their effects. The fixed fields need not have
                 the same old codes to share the same assignment. *)
              let assignment_key=if not local then None else
                let deltas=List.filter(fun (p,_)->List.mem group_of_place.(p) relational)tr.delta in
                Some(Fixed_and_moving(key,deltas)) in
              Mixed{movement;project_source;project_target=VarsSet.from_list overwritten;fixed_values=assigned},
              assignment_key in
          update,assignment_key,write_set,relation
        end) in
      let level=List.fold_left max 0 write_set in
      Option.iter(fun _->incr completed_events;event_sample "event_complete" [];active_event:=None)profile_events;
      {provenance=[tr.id];update;assignment_key;same_write_union=false;read_support;write_set;id=tr.id;guard;overflow;affected;level;relation}
      end
    )event_indices in
    mark "events";
    let global=defer(fun ()->any(Array.to_list(Array.map(fun (e:event)->Deferred.force e.relation &&& all(Array.to_list(Array.mapi(fun i fld->
      if List.mem i e.affected then t else all(List.map2 equal_var(Array.to_list fld.current)(Array.to_list fld.next)))fields)))events))) in
    let place_support=Array.map(List.sort_uniq Int.compare)token_support in
    let constraint_diagnostics=
      (if Hashtbl.length overflow_certificates=0 then [] else [
        "overflow_guard_signatures",`Int(Hashtbl.length overflow_certificates);
        "certified_overflow_terms_removed",`Int !removed_overflow_terms]) @
      (if relaxed_domain then ["ltl_domain",`String "reachable_state_overapproximation";
        "control_phases",`Int(Option.fold ~none:0 ~some:(fun p->Array.length p.Phase_domain.zeros)phase);
        "phase_disabled_transitions",`Int !phase_disabled] else []) @
      (if constraints=[] then [] else [
        "candidates",`Int(List.length constraints);"encoded",`Int(List.length admitted);
        "domain_factors",`Int(List.length admitted);
        "guard_nodes_before",`Int !guard_nodes_before;"guard_nodes_after",`Int !guard_nodes_after;
        "rejected",`Assoc(Hashtbl.to_seq rejections |> Seq.map(fun (reason,n)->reason,`Int n) |> List.of_seq);
        "constrained_events",`Int !constrained_events;"disabled_events",`Int !pruned_events]) in
    {phase_components=None;phase_image=None;and_exists_many_bounded=None;and_exists_many=None;and_exists_flip_bounded=None;and_exists_assign_except=None;and_exists_assign=None;constraint_diagnostics;preparation_timings=List.rev !preparation_timings;event_groups=[||];filter_frontier=false;relation_partitions=None;explore_events=events;image_events=events;preimage_events=events;effect_fusion_stats={before=Array.length events;after=Array.length events;families=0;fused_transitions=0};metrics=metrics();required_variables=Z.to_int layout.required;net;config;fields;place_support;dependency=None;tokens=Some now;reduction=Some reduction;bounds;certified=Reduction.certified reduction;vars;domain;initial;events;global}
end
