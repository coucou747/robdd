open Status

let compile_each ?(skip=[]) ?(timed=false) ~workers ~check ~before_read properties on_automaton =
 let input=Unix.open_process_args_in "setsid"
   (Array.of_list(["setsid";"--";"python3";(Script_path.resolve "mcc_ltl.py");properties;"--stream";string_of_int workers] @ skip)) in
 let read_line=
   if not timed then fun ()->input_line input else
   let fd=Unix.descr_of_in_channel input in
   let chunk=Bytes.create 8192 and pos=ref 0 and available=ref 0 in
   let rec read line =
     check();
     if !pos= !available then begin
       let ready,_,_=Unix.select [fd] [] [] 0.05 in
       if ready<>[] then begin
         available:=Unix.read fd chunk 0 (Bytes.length chunk);
         pos:=0;
         if !available=0 then raise End_of_file
       end;
       read line
     end else match Bytes.index_from_opt chunk !pos '\n' with
     | Some stop when stop< !available->
       Buffer.add_subbytes line chunk !pos (stop- !pos);
       pos:=stop+1;Buffer.contents line
     | _->
       Buffer.add_subbytes line chunk !pos (!available- !pos);
       pos:= !available;
       if Buffer.length line>4*1024*1024 then raise Early_proofs.Budget;
       read line in
   fun ()->read (Buffer.create 8192) in
 let completed=ref false in
 Fun.protect ~finally:(fun()->
   if not !completed then begin
     let pid=Unix.process_in_pid input in
     (try Unix.kill (-pid) Sys.sigkill with Unix.Unix_error(Unix.ESRCH,_,_)->());
     (try Unix.kill pid Sys.sigkill with Unix.Unix_error(Unix.ESRCH,_,_)->());
     ignore(Unix.close_process_in input)
   end) (fun()->
   let open Yojson.Safe.Util in
   let rec read converter =
     check();before_read();
     let json=match read_line () with
       | line->Yojson.Safe.from_string line
       | exception End_of_file->fail Internal_error "LTL compiler interrupted" in
     match member "status" json,member "automaton" json with
     | `String "SOLVED",_ ->
       let status=Unix.close_process_in input in
       completed:=true;
       if status<>Unix.WEXITED 0 then fail Internal_error "LTL compiler interrupted";
       converter
     | `String "UNSUPPORTED",_ -> fail Unsupported (member "message" json |> to_string)
     | `String "INVALID_INPUT",_ -> fail Invalid_input (member "message" json |> to_string)
     | `Null,`Null -> read (member "converter" json)
     | `Null,automaton -> on_automaton (member "index" json |> to_int) automaton;read converter
     | _ -> fail Internal_error "invalid LTL compiler result" in
   read `Null)

let rec integer = function
 | `List[`String "constant";`String value] -> Property.Constant(Z.of_string value)
 | `List[`String "tokens";`List ids] -> Property.Tokens(List.map Yojson.Safe.Util.to_string ids)
 | `List[`String "sum";`List xs] -> Property.Sum(List.map integer xs)
 | `List[`String "difference";left;right] -> Property.Difference(integer left,integer right)
 | _ -> fail Internal_error "invalid LTL integer"

let atom = function
 | `List[`String "true"] -> Property.True
 | `List[`String "false"] -> Property.False
 | `List[`String "deadlock"] -> Property.Deadlock
 | `List[`String "fireable";`List ids] -> Property.Fireable(List.map Yojson.Safe.Util.to_string ids)
 | `List[`String "le";left;right] -> Property.Le(integer left,integer right)
 | _ -> fail Internal_error "invalid LTL atom"

(* Erase guards and effects outside the atom support. Real steps still have
   a projected edge, including steps that only change hidden places. Adding
   stutter everywhere also covers terminal words of the original net. *)
type projected_graph = {
  index : int array;
  markings : Z.t array array;
  edges : int list array;
}

let project_graph ~check ~bounds ~sums ~size (net:Petri.t) needed =
 let keep=Array.of_list needed in
 if Array.length keep>24 || (Array.length keep>=Array.length net.places && Array.length keep>8)
 then raise Early_proofs.Budget;
 let index=Array.make (Array.length net.places) (-1) in
 Array.iteri(fun i p->index.(p)<-i)keep;
 let arcs xs=List.filter_map(fun (p,w)->if index.(p)<0 then None else Some(index.(p),w))xs in
 let moves=Hashtbl.create 64 in
 Array.iter(fun (tr:Petri.transition)->
   check();
   let delta=arcs tr.delta in
   if delta<>[] then Hashtbl.replace moves (arcs tr.pre,delta) ()
 )net.transitions;
 let moves=Hashtbl.to_seq_keys moves |> Array.of_seq in
 let bounds=Array.map (Array.get bounds) keep in
 let local_sums=List.filter_map(fun (places,cap)->
   check();
   let retained=Array.to_list places |> List.filter_map(fun p->
     if index.(p)<0 then None else Some index.(p)) in
   if List.length retained<2 then None else Some(retained,cap))sums in
 let within_sums marking=
   List.for_all(fun (places,cap)->
     Z.leq (List.fold_left(fun total p->Z.add total marking.(p))Z.zero places)cap)local_sums in
 let initial=Array.map(fun p->net.places.(p).initial)keep in
 let markings=Array.make size [||] and edges=Array.make size [] in
 let pending=Queue.create() and visited=Hashtbl.create 64 in
 let push m=match Hashtbl.find_opt visited m with
   | Some i->i
   | None->
     let i=Hashtbl.length visited in
     if i=size then raise Early_proofs.Budget;
     Hashtbl.add visited m i;Queue.push (i,m) pending;i in
 ignore(push initial);
 let edge_count=ref 0 in
 while not(Queue.is_empty pending) do
   check();
   let i,m=Queue.pop pending in
   markings.(i)<-m;
   let next=ref [i] in
   Array.iter(fun (guard,delta)->
     check();
     if List.for_all(fun (p,n)->Z.geq m.(p) n)guard then begin
       let marking=Array.copy m in
       List.iter(fun (p,d)->marking.(p)<-Z.add marking.(p) d)delta;
       if Array.for_all2(fun x upper->Option.fold ~none:true ~some:(Z.leq x)upper)marking bounds
          && within_sums marking then next:=push marking::!next
     end
   )moves;
   let next=List.sort_uniq Int.compare !next in
   edge_count:= !edge_count+List.length next;
   if !edge_count>max 65536 (16*size) then raise Early_proofs.Budget;
   edges.(i)<-next
 done;
 let count=Hashtbl.length visited in
 {index;markings=Array.sub markings 0 count;edges=Array.sub edges 0 count}

let project_labels ~check net graph atoms =
 let place=Property.place_lookup net and transition=Property.transition_lookup net in
 let index=graph.index in
 let arcs xs=List.map(fun (p,w)->index.(p),w)xs in
 let concrete=Property.concrete_predicate_with
   ~tokens:(fun marking->List.fold_left(fun n id->Z.add n marking.(index.(place id)))Z.zero)
   ~fireable:(fun ids->
     let guards=List.map(fun id->arcs (transition id).Petri.pre)ids in
     fun m->List.exists(List.for_all(fun (p,n)->Z.geq m.(p) n))guards) in
 let predicates=List.map concrete atoms |> Array.of_list in
 Array.map(fun marking->check();Array.map(fun holds->holds marking)predicates)graph.markings

let projection ~check ~bounds ?(sums=[]) ?(size=4096) net atoms =
 let places=match Ltl_structure.affected_places ~check net atoms with
   | Some places->places
   | None->raise Early_proofs.Budget in
 let graph=project_graph ~check ~bounds ~sums ~size net places in
 project_labels ~check net graph atoms,graph.edges,Array.length graph.markings


let projection_accepts ?(size=32768) ~check labels edges automaton =
 let open Yojson.Safe.Util in
 let rec label = function
   | `List[`String "constant";`Bool b]->fun _->b
   | `List[`String "ap";`String atom]->
     let i=int_of_string (String.sub atom 1 (String.length atom-1)) in
     fun values->values.(i)
   | `List[`String "not";arg]->let f=label arg in fun values->not(f values)
   | `List[`String op;left;right] when op="and" || op="or"->
     let l=label left and r=label right in
     if op="and" then (fun v->l v && r v) else (fun v->l v || r v)
   | _->fail Internal_error "invalid projected LTL label" in
 let accepting=member "accepting" automaton |> to_list |> List.map to_int in
 let aut=member "edges" automaton |> to_list |> List.map(fun targets->
   to_list targets |> List.map(function
     | `List[guard;`Int target]->label guard,target
     | _->fail Internal_error "invalid projected LTL edge")) |> Array.of_list in
 let successors=Array.make size [] and predecessors=Array.make size [] in
 let accepting_product=Array.make size false in
 let seen=Hashtbl.create 512 and pending=Queue.create() in
 let push s q=match Hashtbl.find_opt seen (s,q) with
   | Some i->i
   | None->
     let i=Hashtbl.length seen in
     if i=size then raise Early_proofs.Budget;
     Hashtbl.add seen (s,q)i;Queue.push(i,s,q)pending;
     accepting_product.(i)<-List.mem q accepting;i in
 ignore(push 0 (member "start" automaton |> to_int));
 let edge_count=ref 0 in
 while not(Queue.is_empty pending) do
   check();
   let i,s,q=Queue.pop pending in
   let targets=List.fold_left(fun next (test,r)->
     if test labels.(s) then List.fold_left(fun acc t->check();push t r::acc)next edges.(s)
     else next)[] aut.(q) |> List.sort_uniq Int.compare in
   edge_count:= !edge_count+List.length targets;
   if !edge_count>size*8 then raise Early_proofs.Budget;
   successors.(i)<-targets;
   List.iter(fun j->predecessors.(j)<-i::predecessors.(j))targets
 done;
 let order=ref [] and visited=Array.make size false in
 let stack=Stack.create() in
 let visit i=if not visited.(i) then begin
   visited.(i)<-true;Stack.push(i,successors.(i))stack
 end in
 visit 0;
 while not(Stack.is_empty stack) do
   check();
   match Stack.pop stack with
   | i,[]->order:=i::!order
   | i,j::rest->Stack.push(i,rest)stack;visit j
 done;
 Array.fill visited 0 size false;
 let exception Accepting in
 let todo=Stack.create() in
 let push i=if not visited.(i) then (visited.(i)<-true;Stack.push i todo) in
 try
   List.iter(fun start->
     if not visited.(start) then begin
       let count=ref 0 and accepting=ref false in
       push start;
       while not(Stack.is_empty todo) do
         check();
         let i=Stack.pop todo in
         incr count;accepting:= !accepting || accepting_product.(i);
         List.iter push predecessors.(i)
       done;
       if !accepting && (!count>1 || List.mem start successors.(start)) then raise Accepting
     end)!order;
   false
 with Accepting->true

let prove_symmetry ~check ~deadline ~progress ~skip (net:Petri.t) config properties publish =
 let open Yojson.Safe.Util in
 let check ()=check();if Unix.gettimeofday()>=deadline then raise Early_proofs.Budget in
 if Array.length net.places<=512 && Array.length net.transitions<=1024 then begin
   let generators=Pt_observation_symmetry.detect ~check net in
   if generators<>[] then begin
     let cached=ref None in
     let limit=max 1024 (min 32_768 (Config.memory_bytes config.Config.memory/65_536)) in
     ignore(compile_each ~timed:true ~skip ~workers:1 ~check ~before_read:ignore properties (fun _ automaton->
       let id=member "id" automaton |> to_string in
       let atoms=member "atoms" automaton |> to_list |> List.map atom in
       let preserved=Pt_observation_symmetry.preserving ~check net atoms generators in
       if preserved<>[] then begin
         let now=Unix.gettimeofday() in
         let until=min deadline (now+.18.) in
         let check_local ()=check();if Unix.gettimeofday()>=until then raise Early_proofs.Budget in
         try
           progress "properties" (Some("ltl_symmetry "^id));
           let markings,edges=match !cached with
             | Some(group,Some graph) when group=preserved->graph
             | Some(group,None) when group=preserved->raise Early_proofs.Budget
             | _->
               cached:=Some(preserved,None);
               let markings,edges=Pt_observation_symmetry.graph ~check:check_local ~limit net preserved in
               let edges=Array.mapi(fun i targets->if targets=[] then [i] else targets)edges in
               cached:=Some(preserved,Some(markings,edges));
               markings,edges in
           let concrete=Property.concrete_predicate ~check:check_local net in
           let predicates=List.map concrete atoms |> Array.of_list in
           let labels=Array.map(fun m->check_local();Array.map(fun holds->holds m)predicates)markings in
           let answer=not(projection_accepts ~size:(limit*4) ~check:check_local labels edges automaton) in
           publish id answer (Array.length markings)
         with Early_proofs.Budget->()
       end))
   end
 end

let prove_projections ~check ~deadline ~progress ~skip ~structure net config properties publish =
 let open Yojson.Safe.Util in
 let bounds=Array.copy structure.Ltl_structure.bounds and sums=ref structure.sums in
 if Array.exists Option.is_none bounds then begin
   try
     let now=Unix.gettimeofday() in
     let limit=now+.(deadline-.now)*.0.2 in
     let check ()=check();if Unix.gettimeofday()>=limit then raise Early_proofs.Budget in
     let reduction=Reduction.analyze ~check net config in
     Array.iteri(fun p b->
       if b then begin
         let value=(Reduction.bounds reduction).(p) in
         bounds.(p)<-Some(Option.fold ~none:value ~some:(Z.min value)bounds.(p))
       end)(Reduction.certified reduction);
     sums:= !sums @ Reduction.reachable_sums reduction
   with Early_proofs.Budget->()
 end;
 let size=max 4096 (min 16_384 (Config.memory_bytes config.Config.memory/65_536)) in
 let dependencies=lazy(Property_cone.create ~check net) in
 let cache=Hashtbl.create 4 in
 let graph ~check places=
   match Hashtbl.find_opt cache places with
   | Some graph->graph
   | None->
     let graph=project_graph ~check ~bounds ~sums:!sums ~size net places in
     if Hashtbl.length cache<4 && Array.length graph.markings<=4096 then Hashtbl.add cache places graph;
     graph in
 ignore(compile_each ~timed:true ~skip ~workers:1 ~check ~before_read:(fun()->())
   properties (fun _ automaton->
     let id=member "id" automaton |> to_string in
     progress "properties" (Some("ltl_projection "^id));
     let now=Unix.gettimeofday() in
     let limit=now+.min 2. (max 0. (deadline-.now)) in
     let check ()=check();if Unix.gettimeofday()>=limit then raise Early_proofs.Budget in
     try
       let atoms=member "atoms" automaton |> to_list |> List.map atom in
       let rec verify remaining places =
         let current=graph ~check places in
         let labels=project_labels ~check net current atoms in
         if not(projection_accepts ~check labels current.edges automaton) then begin
           publish id (Array.length current.markings);true
         end
         else if remaining>0 then
           Option.fold ~none:false ~some:(verify(remaining-1))
             (Property_cone.refine ~check ~bounds (Lazy.force dependencies) places)
         else false in
       Option.iter(fun places->
         if not(verify 2 places) then
           match Property_cone.support ~check (Lazy.force dependencies) (Property.And atoms) with
           | Some(closed,_) when List.length closed<=24 && closed<>places->ignore(verify 0 closed)
           | _->())(Ltl_structure.affected_places ~check net atoms)
     with Early_proofs.Budget->()))

(* Find a nonnegative integer ranking, with a bounded search. Every firing
   must strictly decrease it before we use the result. *)
let terminating ~check (net:Petri.t) =
 if Array.for_all(fun (tr:Petri.transition)->tr.pre<>[])net.transitions &&
    Option.is_some(Petri.acyclic_bounds ~check net) then true else
 let weights=Array.make (Array.length net.places) Z.zero in
 let delta (tr:Petri.transition)=
  List.fold_left(fun sum (i,d)->Z.add sum (Z.mul weights.(i) d))Z.zero tr.delta in
 let rec pass remaining =
  if remaining=0 then false else
  let changed=ref false in
  Array.iter(fun (tr:Petri.transition)->
    check();
    if Z.sign(delta tr)>=0 then begin
      changed:=true;
      List.iter(fun (i,d)->weights.(i)<-Z.max Z.zero (Z.sub weights.(i) d))tr.delta
    end)net.transitions;
  not !changed || pass (remaining-1) in
 Array.length net.transitions<=4096 && pass 16

type measurement = { name:string; mutable calls:int; mutable seconds:float }

module Make(B:Robdds.Intf.S with type var=int) = struct
 module S=Symbolic.Make(B)
 module P=Property.Make(B)
 open B

 type layers = { seen : B.t array; frontier : B.t array }
 type buchi_checkpoint =
   | Winning of B.t array * layers option
   | Terminal_approach of B.t array * layers
   | Accepting_sink of layers

 let backward_layers ~check ~empty ~extend ~stop ~predecessor ~save region initial =
   let rec loop layer =
     if empty layer.frontier then layer.seen else begin
       check();
       extend layer.frontier;
       if stop layer.frontier then layer.seen else begin
         let pre=predecessor layer.frontier in
         let frontier=Array.mapi(fun q states->states &&& not' layer.seen.(q) &&& pre q)region in
         let seen=Array.mapi(fun q states->states ||| frontier.(q))layer.seen in
         let next={seen;frontier} in
         save next;
         loop next
       end
     end in
   save initial;
   loop initial

 let solve ?(on_counterexample=(fun _ _->())) ~check ~progress ~deadline ~reclaim
     ?(profile:((string * Yojson.Safe.t) list -> unit) option) ?population ?(memory_status=fun ()->[])
     ?(with_operation_check=fun ~check run->check();run ())
     ?and_exists_bounded
     ?(automatic=false) ?(on_the_fly=false) ?(skip=[]) model reached properties =
  let open Yojson.Safe.Util in
  let solve_started=Unix.gettimeofday() in
  let guarded_pre=
   if (S.Model.config model).relation="local" then Sys.getenv_opt "MCC_LTL_GUARDED_PRE" else None in
  let per_guard=guarded_pre=Some "1" and shared_guard=guarded_pre=Some "shared" in
  let terminal_cycles=terminating ~check (S.Model.net model) in
  let deadlocks=lazy(S.Image.deadlocks ~check model reached) in
  let validate=Property.validator (S.Model.net model) in
  let atom_cache=Hashtbl.create 32 in
  let predicate ~check formula =
   match Hashtbl.find_opt atom_cache formula with
   | Some set -> set
   | None ->
     validate formula;
     let set=match formula with
      | Property.Deadlock -> Lazy.force deadlocks
      | _ -> P.evaluate ~check model reached formula in
     Hashtbl.add atom_cache formula set;
     set in
  let restrict source set=match source with None->set | Some guard->guard &&& set in
  let event_subset_ref=ref None in
  let empty product=Array.for_all (equals f) product in
  let intersects point set=not(equals f (point &&& set)) in
  let step_json q firing target =
   `Assoc["transition",(match firing with Some id->`String id | None->`Null);
          "automaton_source",`Int q;"automaton_target",`Int target] in
  let sampled_paths=lazy(
   Explicit.sample_deadlocks ~check ~samples:256 ~steps:64 (S.Model.net model)
   |> Seq.map(fun (path,marking)->
     List.map(fun (id,m)->id,S.Model.marking model m)path,marking,S.Model.marking model marking)
   |> Seq.memoize) in

  let completed=ref [] and schedule_attempts=ref [] in
  let attempt_started=Hashtbl.create 4 and last_profile_sample=ref `Null in
  let checkpoints=Hashtbl.create 4 and recent=ref [] and resumes=ref 0 in
  let preimage_checkpoints=Hashtbl.create 4 in
  let layer_roots layer=Array.length layer.seen+Array.length layer.frontier in
  let checkpoint_roots = function
    | Winning(region,layers)->Array.length region+Option.fold ~none:0 ~some:layer_roots layers
    | Terminal_approach(region,layers)->Array.length region+layer_roots layers
    | Accepting_sink layers->layer_roots layers in
  let memory_fields () =
    ["atom_cache_roots",`Int(Hashtbl.length atom_cache);
     "checkpoint_roots",`Int(Hashtbl.fold(fun _ checkpoint n->n+checkpoint_roots checkpoint)checkpoints 0);
     "preimage_retained_roots",`Int(Hashtbl.fold(fun _ (source,_,cursor) n->
       n+1+Bool.to_int(Option.is_some source)+S.Image.preimage_retained_roots cursor)preimage_checkpoints 0);
     "preimage_checkpoints",`Int(Hashtbl.length preimage_checkpoints)] @ memory_status() in
  let recovery=ref [] and active_attempt=ref None in
  let forget id =
   Hashtbl.remove checkpoints id;
   Hashtbl.remove preimage_checkpoints id;
   recent:=List.filter ((<>) id) !recent in
  let clear_checkpoints () =
   Hashtbl.clear atom_cache;
   Hashtbl.clear checkpoints;
   Hashtbl.clear preimage_checkpoints;
   recent:=[] in
  let save id checkpoint =
   (match !recent with
    | first::_ when first=id->()
    | _->
      recent:=List.filter ((<>) id) !recent;
      recent:=id::!recent;
      List.iteri(fun i key->if i>=4 then begin
        Hashtbl.remove checkpoints key;
        Hashtbl.remove preimage_checkpoints key
      end)!recent;
      recent:=List.filteri(fun i _->i<4)!recent);
   Hashtbl.replace checkpoints id checkpoint in
  let verify ?event_ids ?(concrete_only=false) ?(publish=true) ?(check_run=check)
      ?(resumable=false) ?(bounded=true) query =
   let exception Trace_budget in
   let id=member "id" query |> to_string in
   let checkpoint=if resumable then Hashtbl.find_opt checkpoints id else None in
   let checkpoint_stage=match checkpoint with
     | None->`Null | Some(Winning(_,None))->`String "buchi_outer"
     | Some(Winning(_,Some _))->`String "buchi_backward"
     | Some(Terminal_approach _)->`String "terminal_approach"
     | Some(Accepting_sink _)->`String "accepting_sink" in
   if Option.is_some checkpoint then incr resumes;
   let save checkpoint=if resumable then save id checkpoint in
   let petri_pre ?source target =
     if equals target f || (not on_the_fly && equals target reached) then restrict source target
     else
       let events= !event_subset_ref in
       let may_resume=resumable && Option.is_none events in
       let and_exists_bounded=if resumable && bounded then and_exists_bounded else None in
       let cursor,saved=match Hashtbl.find_opt preimage_checkpoints id with
         | Some(guard,key,cursor) when may_resume && Option.equal equals guard source && equals key target->cursor,true
         | _previous->let cursor=S.Image.start_preimage ?source ?events ?and_exists_bounded model target in
           (* A cursor for a different source/target is stale. Replace it now
              so an interruption of this new preimage can resume next slice. *)
           let saved=may_resume in
           if saved then Hashtbl.replace preimage_checkpoints id (source,target,cursor);
           cursor,saved in
       let predecessors=with_operation_check ~check:check_run (fun()->
         S.Image.resume_preimage ~check:check_run cursor) in
       if saved then Hashtbl.remove preimage_checkpoints id;
       let stuttering=if on_the_fly && not(Lazy.is_val deadlocks) then
         S.Image.deadlocks ~check:check_run model (restrict source target)
         else restrict source (target &&& Lazy.force deadlocks) in
       reached &&& (predecessors ||| stuttering) in
   progress ((if concrete_only then "ltl_witness_probe "
     else if Option.is_some checkpoint then "ltl_resumed " else "ltl_product ")^id);
   let started=Unix.gettimeofday() and next_sample=ref 0. in
   if resumable then Hashtbl.replace attempt_started id started;
   let metric name={name;calls=0;seconds=0.} in
   let atoms_cost=metric "atoms" and labels_cost=metric "labels"
   and pre_cost=metric "petri_pre" and post_cost=metric "petri_post"
   and post_image_cost=metric "post_image" and post_deadlock_cost=metric "post_deadlocks"
   and witness_cost=metric "witness" in
   let forward_rounds=ref 0 and backward_rounds=ref 0 and fixpoints=ref 0 in
   let event_subset=Option.map(fun ids->
     let selected=Hashtbl.create(List.length ids) in
     List.iter(fun id->Hashtbl.replace selected id ())ids;
     Array.to_list(S.Model.events model)
     |> List.filter(fun (event:S.event)->Hashtbl.mem selected(S.Model.event_id event))
     |> Array.of_list)event_ids in
   event_subset_ref:=event_subset;
   let method_used=ref(if Option.is_some event_subset then "por_ample_witness" else "buchi_fixpoint") in
   let product_slots=List.length(member "edges" query |> to_list) in
   let stats now =
    let counters=List.map(fun m->m.name,`Assoc["calls",`Int m.calls;"seconds",`Float m.seconds])
      [atoms_cost;labels_cost;pre_cost;post_cost;post_image_cost;post_deadlock_cost;witness_cost] in
    ["id",`String id;"seconds",`Float(now-.started);"method",`String !method_used;
     "resumed_from",checkpoint_stage;
     "forward_rounds",`Int !forward_rounds;"backward_rounds",`Int !backward_rounds;
     "fixpoint_iterations",`Int !fixpoints;
     "product_state_slots",`Int product_slots] @ counters @ memory_fields() in
   let sample now operation =
    Option.iter(fun emit->
      next_sample:=now+.3.;
      let entry=`Assoc(("active_operation",`String operation)::stats now) in
      last_profile_sample:=entry;
      emit ["current",entry;
            "completed",`List(List.rev !completed);"recovery",`List !recovery;
            "schedule_attempts",`List(List.rev !schedule_attempts)])profile in
   active_attempt:=Some id;
   sample started "formula_start";
   let measure counter f =
    match profile with
    | None->f()
    | Some _->
      let before=Unix.gettimeofday() in
      if counter.calls=0 || before>= !next_sample then sample before counter.name;
      Fun.protect ~finally:(fun()->
        counter.calls<-counter.calls+1;
        counter.seconds<-counter.seconds+.Unix.gettimeofday()-.before) f in
   let atoms=measure atoms_cost (fun()->
     member "atoms" query |> to_list |> List.map(fun json->predicate ~check:check_run (atom json)) |> Array.of_list) in
   let rec label = function
    | `List[`String "constant";`Bool value] -> if value then reached else f
    | `List[`String "ap";`String name] ->
      if String.length name<2 || name.[0]<>'p' then fail Internal_error "invalid Büchi atom name";
      atoms.(int_of_string(String.sub name 1 (String.length name-1)))
    | `List[`String "not";guard] -> reached &&& not'(label guard)
    | `List[`String "and";a;b] -> label a &&& label b
    | `List[`String "or";a;b] -> label a ||| label b
    | _ -> fail Internal_error "invalid Büchi label" in
   let edges=measure labels_cost (fun()->member "edges" query |> to_list |> List.map(fun row->
     to_list row |> List.filter_map(function
      | `List[guard;`Int target] ->
        let source=label guard in
        if equals source f then None else Some(source,target)
      | _ -> fail Internal_error "invalid Büchi edge")) |> Array.of_list) in
   let accepting=Array.make (Array.length edges) false in
   List.iter(fun q->accepting.(to_int q)<-true)(member "accepting" query |> to_list);
   let start=member "start" query |> to_int in
   let concrete_witness () =
    method_used:="concrete_lasso";
    let net=S.Model.net model in
    let events=Array.to_list net.transitions in
    let choose random choices=List.nth choices (Random.State.int random (List.length choices)) in
    let random=Random.State.make [|1270|] in
    let walk _ =
     let visited=Hashtbl.create 96 in
     let rec play depth last_accept q marking path =
      check_run();
      match Hashtbl.find_opt visited (q,marking) with
      | Some from when last_accept>=from ->
        Some(`Assoc["loop_start",`Int from;"steps",`List(List.rev path)])
      | _ when depth=96 ->None
      | previous ->
        if Option.is_none previous then Hashtbl.add visited (q,marking) depth;
        let last_accept=if accepting.(q) then depth else last_accept in
        let point=lazy(S.Model.marking model marking) in
        let choices=List.filter_map(fun (guard,target)->
          if equals guard reached || intersects (Lazy.force point) guard then Some target else None)edges.(q) in
        match choices with
        | []->None
        | _->
          let target=choose random choices in
          let firing,next=match List.filter(fun tr->Petri.enabled tr marking)events with
            | []->None,marking
            | enabled->let tr=choose random enabled in Some tr.id,Petri.fire tr marking in
          play (depth+1) last_accept target next (step_json q firing target::path) in
     play 0 (-1) start (Petri.initial net) [] in
    Seq.init 24 walk |> Seq.find_map Fun.id in
   let incoming_guards=
    if shared_guard then begin
     let guards=Array.make (Array.length edges) [] in
     Array.iter(List.iter(fun (guard,dst)->guards.(dst)<-guard::guards.(dst)))edges;
     Array.map S.Arithmetic.any guards
    end else [||] in
   (* An automaton edge consumes the label of the source marking. A slice
      contains the markings for one automaton state, without extra BDD bits. *)
   let predecessor ?(check_step=check_run) step target =
    let memo=ref [] in
    let cached source set =
     match List.find_opt(fun (guard,key,_)->Option.equal equals source guard && equals key set) !memo with
     | Some(_,_,value) -> value
     | None ->
       check_step();
       let value=measure pre_cost (fun()->step ?source set) in
       memo:=(source,set,value)::!memo;
       value in
    let guard_unions=ref [] in
    let shared_source states =
      if not shared_guard || equals states f || equals states reached then None
      else match List.find_opt(fun (key,_)->equals key states) !guard_unions with
      | Some(_,source)->source
      | None->
        let sources=Array.to_list(Array.mapi(fun dst other->
          if equals states other then incoming_guards.(dst) else f)target) in
        let mask=S.Arithmetic.any sources in
        let source=if equals mask reached then None else Some mask in
        guard_unions:=(states,source)::!guard_unions;
        source in
    let incoming=Array.map(fun states->lazy(cached (shared_source states) states))target in
    fun q->List.fold_left(fun set (guard,dst)->
      let predecessors=
        if per_guard && not(equals guard reached) then cached (Some guard) target.(dst)
        else guard &&& Lazy.force incoming.(dst) in
      set ||| predecessors)f edges.(q) in
   let accept_in region=Array.mapi(fun q states->if accepting.(q) then states else f)region in
   (* Least fixed point for reaching the seed along edges inside the current
      approximation. Only the newly discovered layer needs a predecessor. *)
   let backward ?(check_step=check_run) ?(stop=fun _->false)
       ?initial ?(save=ignore) ~extend ~step region seed =
    let initial=Option.value ~default:{seen=seed;frontier=seed} initial in
    backward_layers ~check:check_step ~empty ~stop ~save
      ~extend:(fun frontier->incr backward_rounds;extend frontier)
      ~predecessor:(predecessor ~check_step step) region initial in
   (* Greatest fixed point of states that can reach an accepting state
      and then take another edge inside the approximation. *)
   let has_initial region=intersects (S.Model.initial model) region.(start) in
   let rec winning ~admissible ~step region initial =
    if not(admissible region) then None else
    let ()=incr fixpoints in
    save(Winning(region,initial));
    check_run();
    let seed=match initial with
      | Some layer->layer.seen
      | None->
        let pre=predecessor step region in
        Array.mapi(fun q states->if accepting.(q) then states &&& pre q else f)region in
    let next=backward ?initial ~save:(fun layer->save(Winning(region,Some layer)))
      ~extend:ignore ~step region seed in
    if Array.for_all2 equals region next then Some next else winning ~admissible ~step next None in
   let winning_from ~admissible ~step initial =
    match checkpoint with
    | Some(Winning(region,layer))->winning ~admissible ~step region layer
    | _->winning ~admissible ~step initial None in
   let universe=Array.map(fun _->reached)edges in
   let layers ~check_step ?stop ~step region seed =
    let frontiers=ref [] and count=ref 0 in
    let seen=backward ~check_step ?stop ~extend:(fun layer->
      if !count>=4096 then raise Trace_budget;
      incr count;frontiers:=layer::!frontiers) ~step region seed in
    seen,Array.of_list(List.rev !frontiers) in

   let counterexample ~check_trace ~initial_state ~initial_point ~initial_marking ~prefix region approach repeat =
    progress ("ltl_counterexample "^id);
    let layers=ref approach in
    let rank q point =
     let rec find i =
      check_trace();
      if i=Array.length !layers then fail Internal_error "Büchi witness has no accepting continuation";
      if intersects point (!layers).(i).(q) then i else find (i+1) in
     find 0 in
    let successor q point marking goal =
     let choices=List.filter(fun (guard,dst)->intersects point guard && not(equals f goal.(dst)))edges.(q) in
     let choose next =
      let encoded=S.Model.marking model next in
      if equals encoded f then fail Internal_error "Büchi witness left the encoded domain";
      List.find_map(fun (_,dst)->if intersects encoded goal.(dst) then Some(dst,encoded,next) else None)choices in
     let enabled=ref false in
     let firing=Array.find_map(fun (tr:Petri.transition)->
       check_trace();
       let is_enabled=Petri.enabled tr marking in
       if is_enabled then enabled:=true;
       let allowed=match event_ids with None->true | Some ids->List.mem tr.id ids in
       if is_enabled && allowed then
        Option.map(fun step->Some tr.id,step)(choose(Petri.fire tr marking))
       else None)(S.Model.net model).transitions in
     match firing with
     | Some step->step
     | None when not !enabled ->
       (match choose marking with
        | Some step->None,step
        | None->fail Internal_error "missing Büchi deadlock step")
     | None->fail Internal_error "missing Büchi firing" in
    let q=ref initial_state and point=ref initial_point and marking=ref initial_marking in
    let depth=ref(rank !q !point) in
    let visited=Hashtbl.create 16 and steps=ref(List.rev prefix)
    and index=ref(List.length prefix) and loop=ref None in
    while Option.is_none !loop do
     check_trace();
     if !index>=4096 then raise Trace_budget;
     match if !depth=0 then Hashtbl.find_opt visited (!q,!marking) else None with
     | Some from -> loop:=Some from
     | None ->
       if !depth=0 then Hashtbl.add visited (!q,!marking) !index;
       let goal=if !depth=0 then region else (!layers).(!depth-1) in
       let firing,(target,encoded,next)=successor !q !point !marking goal in
       steps:=step_json !q firing target::!steps;
       incr index;
       if !depth=0 then begin
         layers:=repeat;
         depth:=rank target encoded
       end else decr depth;
       q:=target;point:=encoded;marking:=next
    done;
    `Assoc["loop_start",`Int(Option.get !loop);"steps",`List(List.rev !steps)] in
   let from_initial ~check_trace region approach repeat =
    counterexample ~check_trace ~initial_state:start ~initial_point:(S.Model.initial model)
      ~initial_marking:(Petri.initial (S.Model.net model)) ~prefix:[] region approach repeat in
   let witness_on_path region (path,terminal,point) =
    (* Only keep automaton edges on this concrete path, working backwards
       from the Büchi states that accept at its terminal marking. *)
    let suffix=Array.map(fun set->intersects point set)region in
    if not(Array.exists Fun.id suffix) then None else
    let viable,steps=List.fold_left(fun (suffix,steps) (firing,source)->
      check_run();
      let successors=Array.map(fun outgoing->
        List.find_map(fun (guard,target)->
          if suffix.(target) && intersects source guard then Some target else None)outgoing)edges in
      Array.map Option.is_some successors,(firing,successors)::steps)
      (suffix,[])path in
    if not viable.(start) then None else
    let q,prefix=List.fold_left(fun (q,prefix) (firing,successors)->
      let target=Option.get successors.(q) in
      target,step_json q (Some firing) target::prefix)(start,[])steps in
    Some(q,List.rev prefix,terminal,point) in
   let buchi_proof () =
    if terminal_cycles then begin
      method_used:="terminal_cycles";
      (* Every infinite path in the ranked net stutters at a deadlock. *)
      let terminal=Array.map(fun _->Lazy.force deadlocks)edges in
      let stay ?source set=restrict source set in
      let winning_region=match checkpoint with
        | Some(Terminal_approach(region,_))->Some region
        | _->winning_from ~admissible:(fun region->not(empty region)) ~step:stay terminal in
      match winning_region with
      | None -> None
      | Some region ->
        let target=accept_in region in
        let initial=match checkpoint with Some(Terminal_approach(_,layer))->Some layer | _->None in
        (match if Option.is_some initial then None else Seq.find_map (witness_on_path region) (Lazy.force sampled_paths) with
         | Some(q,prefix,marking,point) ->
           Some(fun ~check_trace->
             let _,repeat=layers ~check_step:check_trace ~step:stay region target in
             counterexample ~check_trace ~initial_state:q ~initial_point:point
               ~initial_marking:marking ~prefix region repeat repeat)
         | None ->
           let reached=backward ?initial ~save:(fun layer->save(Terminal_approach(region,layer)))
             ~stop:has_initial ~extend:ignore ~step:petri_pre universe target in
           if has_initial reached then Some(fun ~check_trace->
             let _,approach=layers ~check_step:check_trace ~stop:has_initial ~step:petri_pre universe target in
             let _,repeat=layers ~check_step:check_trace ~step:stay region target in
             from_initial ~check_trace region approach repeat) else None)
    end else
      let ()=method_used:="buchi_fixpoint" in
      Option.map(fun region ~check_trace->
        let _,ranks=layers ~check_step:check_trace ~step:petri_pre region (accept_in region) in
        from_initial ~check_trace region ranks ranks)
        (winning_from ~admissible:has_initial ~step:petri_pre universe) in
   let sink_proof () =
    if Option.is_some event_subset then buchi_proof () else
    let sinks=Array.mapi(fun q outgoing->
      accepting.(q) && equals reached
        (S.Arithmetic.any (List.filter_map(fun (guard,dst)->if dst=q then Some guard else None)outgoing)))edges in
    if terminal_cycles || not(Array.exists Fun.id sinks) || Sys.getenv_opt "MCC_LTL_ACCEPTING_SINK"=Some "0"
    then buchi_proof () else begin
      method_used:="accepting_sink";
      let complete=Array.for_all2 (fun accepts sink->not accepts || sink)accepting sinks in
      let region=Array.map(fun sink->if sink then reached else f)sinks in
      let initial=Array.mapi(fun q _->if q=start then (S.Model.initial model) else f)edges in
      let deadline=Unix.gettimeofday()+.5. in
      let post ~known source =
        if equals source f then f else
        measure post_cost (fun()->
          let successors=measure post_image_cost (fun()->match event_subset with
           | None->S.Image.post ~exclude:known model source
           | Some events->S.Arithmetic.any(Array.to_list(Array.map(fun (event:S.event)->S.Image.image ~exclude:known model event source)events))) in
          (* For a product starting at the actual initial state, only the
             current frontier needs deadlock stuttering. Constructing the
             deadlock set of the relaxed universe can be far more expensive. *)
          let stuttering=measure post_deadlock_cost (fun()->
            if on_the_fly && not(Lazy.is_val deadlocks) then S.Image.deadlocks ~check:check_run model source
            else source &&& Lazy.force deadlocks) in
          reached &&& (successors ||| stuttering) &&& not' known) in
      let rec search seen frontier history =
        if complete then save(Accepting_sink {seen;frontier});
        check_run();
        let hit=Array.mapi(fun q set->if sinks.(q) then set else f)frontier in
        if not(empty hit) then
          Some(fun ~check_trace->
          let approach=match history with
            | None->snd(layers ~check_step:check_trace ~stop:has_initial ~step:petri_pre universe hit)
            | Some history->
              let _,approach=List.fold_left(fun (target,layers) layer->
                let pre=predecessor ~check_step:check_trace petri_pre target in
                let sources=Array.mapi(fun q set->if equals set f then f else set &&& pre q)layer in
                sources,sources::layers)(hit,[hit])history in
              Array.of_list(List.rev approach) in
          from_initial ~check_trace region approach [|region|])
        else if empty frontier then
          if complete then None else buchi_proof ()
        else if not complete && Unix.gettimeofday()>=deadline then buchi_proof ()
        else begin
          incr forward_rounds;
          let next=Array.map(fun _->f)edges in
          Array.iteri(fun q sources->
            if not(equals sources f) then
              List.iter(fun (label,dst)->next.(dst)<-next.(dst) ||| post ~known:seen.(dst) (sources &&& label))edges.(q))frontier;
          Array.iteri(fun q set->next.(q)<-set &&& not' seen.(q))next;
          let history=if !forward_rounds>=4096 then None
            else Option.map(fun layers->frontier::layers)history in
          search (Array.mapi(fun q set->set ||| next.(q))seen) next history
        end in
      match checkpoint with
      | Some(Accepting_sink layer)->search layer.seen layer.frontier None
      | _->search initial initial (Some [])
    end in
   let proof =
    if not(List.exists(fun (guard,_)->intersects (S.Model.initial model) guard)edges.(start)) then begin
      method_used:="no_initial_edge";None
    end else if concrete_only then
      Option.map(fun path ~check_trace:_->path)(measure witness_cost concrete_witness)
    else match checkpoint with
      | Some(Winning _ | Terminal_approach _)->buchi_proof ()
      | _->sink_proof () in
   if resumable then forget id;
   let verdict=`Bool(Option.is_none proof) in
   let final=publish || Option.is_some proof in
   if final then Progress.verdict (id,verdict);
   let witness=Option.bind proof (fun build->
     let deadline=Unix.gettimeofday()+.2. in
     let check_trace ()=check();if Unix.gettimeofday()>=deadline then raise Trace_budget in
     try Some(measure witness_cost (fun()->build ~check_trace))
     with Trace_budget->None) in
   if final then Option.iter (on_counterexample id) witness;
   if final then Option.iter(fun emit->
     completed:=`Assoc(["verdict",verdict;"trace_available",`Bool(Option.is_some witness)]@
       stats (Unix.gettimeofday()))::!completed;
     emit ["current",`Null;"completed",`List(List.rev !completed);"recovery",`List !recovery;
       "schedule_attempts",`List(List.rev !schedule_attempts)])profile;
   id,verdict,witness in

  let por_attempts=ref 0 and por_witnesses=ref [] in
  let query_seeds query =
   let net=S.Model.net model in
   let places=Hashtbl.create 16 and transition_ids=Hashtbl.create 16 in
   let rec integer = function
    | `List[`String "tokens";`List ids]->List.iter(fun id->Hashtbl.replace places (to_string id) ())ids
    | `List[`String "sum";`List xs]->List.iter integer xs
    | `List[`String "difference";a;b]->integer a;integer b
    | _->() in
   let atom = function
    | `List[`String "fireable";`List ids]->List.iter(fun id->Hashtbl.replace transition_ids (to_string id) ())ids
    | `List[`String "le";a;b]->integer a;integer b
    | _->() in
   List.iter atom (member "atoms" query |> to_list);
   let place_index=Hashtbl.create(Array.length net.places) in
   Array.iteri(fun i (place:Petri.place)->Hashtbl.add place_index place.id i)net.places;
   let transition_index=Hashtbl.create(Array.length net.transitions) in
   Array.iteri(fun i (tr:Petri.transition)->Hashtbl.add transition_index tr.id i)net.transitions;
   let support=Array.init(Array.length net.places)(fun i->[i]) in
   let dependencies=Dependency.make ~net ~place_support:support ~place_variables:support () in
   let seeds=ref [] in
   Hashtbl.iter(fun id ()->Option.iter(fun i->seeds:=i::!seeds)(Hashtbl.find_opt transition_index id))transition_ids;
   Hashtbl.iter(fun id ()->match Hashtbl.find_opt place_index id with
     | None->()
     | Some place->Array.iteri(fun i (tr:Dependency.transition)->
         if List.mem place tr.write_places then seeds:=i::!seeds)dependencies.transitions)places;
   let seeds=List.sort_uniq Int.compare !seeds in
   let seeds=if seeds=[] then List.init(Array.length net.transitions)Fun.id else seeds in
   let candidates=ref [] in
   let add indices=
    let ids=List.map(fun i->(Dependency.transition dependencies i).id)indices |> List.sort_uniq String.compare in
    if ids<>[] && List.length ids<Array.length net.transitions && not(List.mem ids !candidates)
    then candidates:= !candidates@[ids] in
   List.iter(fun seed->
     add [seed];
     let ample=Dependency.ample_set dependencies seed in
     if List.length ample<Array.length net.transitions then add ample
   )(List.filteri(fun i _->i<8)seeds);
   List.filteri(fun i _->i<4) !candidates in
  let exception Por_budget in
  let probe_query query =
   let por_deadline=Unix.gettimeofday()+.5. in
   let por_check ()=check();if Unix.gettimeofday()>por_deadline then raise Por_budget in
   let rec probe = function
    | []->None
    | event_ids::rest->
      (try
        por_check();
        incr por_attempts;
        let result=verify ~event_ids ~publish:false ~check_run:por_check query in
        let _,verdict,_=result in
        if verdict=`Bool false then Some result else probe rest
       with Por_budget->None) in
   let concrete=
    let net=S.Model.net model in
    if Array.length net.transitions>256 || Array.length net.places>256 then None else
    let concrete_deadline=Unix.gettimeofday()+.2. in
    let concrete_check ()=check();if Unix.gettimeofday()>concrete_deadline then raise Por_budget in
    try
     let (_,_,witness) as result=
       verify ~concrete_only:true ~publish:false ~check_run:concrete_check query in
     Option.map(fun _->result)witness
    with Por_budget->None in
   match concrete with
   | Some _->concrete
   | None->
     let result=probe(query_seeds query) in
     Option.iter(fun (id,_,_)->por_witnesses:=id::!por_witnesses)result;
     result in
  let queries=ref [] in
  let reclaim_with_profile () =
    let emit phase =
      Option.iter(fun emit->
        let entry=`Assoc(["id",(match !active_attempt with None->`Null | Some id->`String id);
          "phase",`String phase] @ memory_fields()) in
        recovery:=entry::List.take (min 63 (List.length !recovery)) !recovery;
        emit ["current",entry;"completed",`List(List.rev !completed);"recovery",`List !recovery;
          "schedule_attempts",`List(List.rev !schedule_attempts)])profile in
    emit "before_reclaim";
    clear_checkpoints ();
    reclaim ();
    emit "after_reclaim" in
  let workers=max 1 ((S.Model.config model).Config.workers-1) in
  let converter=compile_each ~timed:true ~skip ~workers ~check ~before_read:(fun()->progress "ltl_automata") properties (fun index query->
    let query=match population with
      | None->query
      | Some quotient->
        match Population.map_ltl_automata quotient (`Assoc["automata",`List[query]]) with
        | Some mapped->List.hd (member "automata" mapped |> to_list)
        | None->fail Invalid_input "population quotient does not preserve LTL labels" in
    queries:=(index,query)::!queries) in
  let queries=List.sort (fun (a,_) (b,_)->Int.compare a b) !queries
    |> List.map(fun (_,query)->query,None) in
  let defer query round why =
    let id=member "id" query |> to_string in
    let reason=match why with
      | Property_schedule.Time->"time"
      | Work->"work"
      | Memory->"memory" in
    let now=Unix.gettimeofday() in
    let elapsed=Option.fold ~none:0. ~some:(fun started->now-.started)
      (Hashtbl.find_opt attempt_started id) in
    let event=`Assoc["id",`String id;"round",`Int round;"outcome",`String reason;
      "attempt_seconds",`Float elapsed;"solver_elapsed_seconds",`Float(now-.solve_started);
      "last_sample",!last_profile_sample] in
    schedule_attempts:=event::!schedule_attempts;
    Option.iter(fun emit->emit ["current",!last_profile_sample;
      "completed",`List(List.rev !completed);"recovery",`List !recovery;
      "schedule_attempts",`List(List.rev !schedule_attempts)])profile;
    progress ("ltl_deferred "^id^" "^reason) in
  let results=Property_schedule.solve ~retry_work:automatic ~wide_slices:automatic ~check ~deadline
    ~memory:(Config.memory_bytes (S.Model.config model).memory) ~reclaim:reclaim_with_profile ~defer queries
    ?work_fallback:(if automatic && Option.is_some and_exists_bounded then
      Some(fun ~check query->
        let id=member "id" query |> to_string in
        Hashtbl.remove preimage_checkpoints id;
        progress ("ltl_native_preimage_fallback "^id);
        verify ~check_run:check ~resumable:true ~bounded:false query)
      else None)
    (fun ~check query->
      check();
      match if on_the_fly && not automatic then probe_query query else None with
      | Some ((id,verdict,_) as result)->Progress.verdict(id,verdict);result
      | None->verify ~check_run:check ~resumable:true query) in
  let verdicts=List.map(fun (id,value,_)->id,value)results in
  let witnesses=List.filter_map(fun (id,_,witness)->Option.map(fun path->id,path)witness)results in
  verdicts,`Assoc["status",`String "SOLVED";"verdicts",`Assoc verdicts;
    "required_variables",`Int (S.Model.required_variables model);"converter",converter;
    "product",`String "symbolic";"terminal_cycles_only",`Bool terminal_cycles;
    "guarded_pre",`Bool(per_guard || shared_guard);
    "on_the_fly",`Bool on_the_fly;
    "fixedpoint_resumes",`Int !resumes;
    "por",`Assoc["mode",`String "bounded_ample_counterexample_probes";
      "attempts",`Int !por_attempts;
      "witnessed_properties",`List(List.map(fun id->`String id)(List.rev !por_witnesses))];
    "counterexamples",`Assoc witnesses]
end
