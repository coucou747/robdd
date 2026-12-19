module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  open Symbolic_arithmetic.Make(B)
  open Symbolic_image.Make(B)
  open Symbolic_explore.Make(B)
  open Symbolic_phase_types.Make(B)
let map_root  ~check transform = function
      | Packed root->Packed(transform ~check root)
      | Factored slices->Factored(List.map(fun(values,root)->check();values,transform ~check root)slices)


let shift_bits ~intersects ~check bits cap amount root =
          if Z.equal amount Z.zero then root else
          let low=ref root and high=ref f in
          List.iteri(fun bit v->
            check();
            let one=Z.testbit amount bit in
            let same,flip=if one then !high,!low else !low,!high in
            let set=polarity_flip [v] (flip &&& assertfalse v) in
            let clear=polarity_flip [v] (flip &&& asserttrue v) in
            low:=(if one then set else same ||| set);
            high:=(if one then same ||| clear else clear))bits;
          let result,overflow=if Z.sign amount<0 then !high,!low else !low,!high in
          if not(equals overflow f) then raise Inconclusive;
          let limit=bits_le (Array.of_list(List.map asserttrue bits)) cap in
          if intersects result (not' limit) then raise Inconclusive;
          result


let shift ~shift_bits ~check counter amount root=shift_bits ~check counter.bits counter.cap amount root


let split ~additive ~additive_mask ~and_exists_many ~variables ~check packed =
          let counter_vars=VarsSet.elements additive_mask in
          let projection=remove_variables (VarsSet.diff !variables additive_mask) packed in
          let entries=ref [] in
          iter(fun bindings->
            check();
            let values=List.map(fun counter->
              List.fold_left (fun (bit,value) v->
                bit+1,(if List.assoc v bindings then Z.logor value (Z.shift_left Z.one bit) else value))
                (0,Z.zero)counter.bits |> snd)additive in
            let cube=all(List.map(fun(v,value)->assertvar v value)bindings) in
            entries:=(values,cube)::!entries)counter_vars projection;
          let entries=Array.of_list(List.rev !entries) in
          let slices=and_exists_many additive_mask packed (Array.map snd entries) in
          Array.to_list(Array.mapi(fun i slice->fst entries.(i),slice)slices)
          |> List.filter(fun(_,slice)->not(equals slice f))


let histogram_value  bits value=
      all(List.mapi(fun bit v->assertvar v (Z.testbit (Z.of_int value)bit))bits)


let expand_member ~histogram_value ~shift_bits ~check block member root =
      let cap=Z.of_int(List.length block.population_members) in
      Array.fold_left(fun result (code,pattern)->
        check();
        let bits=block.histogram.(code) in
        let positive=not'(histogram_value bits 0) in
        let source=root &&& positive in
        if equals source f then result else
          result ||| (shift_bits ~check bits cap Z.minus_one source &&& pattern))f
        (Array.mapi(fun code pattern->code,pattern)member.member_patterns)


let expand_block ~expand_member ~check root block =
      let root=List.fold_left(fun root member->expand_member ~check block member root)
        root block.population_members in
      remove_variables block.histogram_mask root


let expand_populations ~expand_block ~check blocks root=List.fold_left(expand_block ~check)root blocks


let weighted_count ~and_exists_many ~histogram_value ~check blocks vars root =
      if blocks=[] then Z.of_string(count_exact (VarsSet.elements vars)root) else
      let blocks=Array.of_list blocks in
      let ordinary=Array.fold_left(fun vars block->VarsSet.diff vars block.histogram_mask)vars blocks
        |>VarsSet.elements in
      let module Memo=Hashtbl.Make(struct
        type t=int * int * int * B.t
        let equal (a,b,c,x)(d,e,f,y)=a=d && b=e && c=f && B.equals x y
        let hash=Hashtbl.hash
      end) in
      let memo=Memo.create 256 in
      let rec visit group index remaining root =
        check();
        if equals root f then Z.zero else
        if group=Array.length blocks then Z.of_string(count_exact ordinary root)
        else
          let key=group,index,remaining,root in
          match Memo.find_opt memo key with
          | Some answer->answer
          | None->
            let block=blocks.(group) in
            let answer=if index=Array.length block.histogram then
              if remaining<>0 then Z.zero else
              let next=group+1 in
              visit next 0 (if next=Array.length blocks then 0 else List.length blocks.(next).population_members)root
            else
              let bits=block.histogram.(index) in
              let mask=VarsSet.from_list bits in
              let candidates=if index=Array.length block.histogram-1 then [|remaining|]
                else Array.init (remaining+1) Fun.id in
              let children=and_exists_many mask root (Array.map (histogram_value bits) candidates) in
              let sum=ref Z.zero and choose=ref Z.one in
              for n=0 to remaining do
                check();
                if index<Array.length block.histogram-1 || n=remaining then begin
                  let child=children.(if Array.length candidates=1 then 0 else n) in
                  sum:=Z.add !sum (Z.mul !choose (visit group (index+1) (remaining-n) child))
                end;
                if n<remaining then
                  choose:=Z.divexact (Z.mul !choose (Z.of_int(remaining-n))) (Z.of_int(n+1))
              done;!sum in
            if Memo.length memo<65536 then Memo.add memo key answer;
            answer in
      visit 0 0 (List.length blocks.(0).population_members)root


let compile_groups  ~check encoding closures =
      List.map(fun (reachable,entries)->
        check();
        let source=any(List.map(Array.get encoding.local_patterns)entries) in
        let by_increment=Hashtbl.create 8 in
        List.iter(fun(code,delta)->
          check();
          let previous=Option.value ~default:f (Hashtbl.find_opt by_increment delta) in
          Hashtbl.replace by_increment delta (previous ||| encoding.local_patterns.(code)))reachable;
        source,Hashtbl.to_seq by_increment |> List.of_seq |> List.sort(fun(a,_)(b,_)->compare a b))closures


let start_job ~additive ~and_exists_many ~can_factor ~shift ~split ~check ~factor ~counters ~mask ~groups input =
      let input=match input with
        | Packed packed when factor && can_factor && counters<>[]->Factored(split ~check packed)
        | input->input in
      let factored,inputs=match input with
        | Packed packed->false,[None,packed]
        | Factored slices->true,List.map(fun(values,slice)->Some values,slice)slices in
      let groups=if not factored then groups else
        List.map(fun(source,targets)->source,List.map(fun(delta,target)->
          let changes=List.combine counters delta in
          let delta=List.map(fun global->
            match List.find_opt(fun(c,_)->c.place=global.place)changes with
            | Some(_,d)->d | None->Z.zero)additive in
          delta,target)targets)groups in
      let result=Hashtbl.create (List.length inputs) in
      List.iter(fun(key,diagram)->Hashtbl.add result key diagram)inputs;
      let slices=ref inputs and source_groups=ref [] and current=ref None in
      let pending_groups=ref None in
      let committed=ref 0 in
      let rec advance ~check =
        check();
        match !current with
        | Some(key,base,(delta,target)::rest)->
          let destination,shifted=match key with
            | Some values->
              let destination=List.map2 Z.add values delta in
              if List.exists2(fun c value->Z.gt value c.cap)additive destination then raise Inconclusive;
              Some destination,base
            | None->None,List.fold_left2(fun root c amount->shift ~check c amount root)base counters delta in
          let previous=Option.value ~default:f (Hashtbl.find_opt result destination) in
          let next=previous ||| (shifted &&& target) in
          Hashtbl.replace result destination next;
          incr committed;current:=Some(key,base,rest);
          advance ~check
        | Some(_,_,[])->current:=None;advance ~check
        | None->
          match !source_groups with
          | (key,base,targets)::rest->
            source_groups:=rest;
            if not(equals base f) then current:=Some(key,base,targets);
            advance ~check
          | []->match !pending_groups with
            | Some(_,_,[])->pending_groups:=None;advance ~check
            | Some(key,diagram,pending)->
              (* Retain completed groups if a later batch runs out of credit. *)
              let length=min 16 (List.length pending) in
              let batch=Array.of_list(List.take length pending) in
              let bases=and_exists_many mask diagram (Array.map fst batch) in
              source_groups:=Array.to_list(Array.mapi(fun i base->key,base,snd batch.(i))bases);
              pending_groups:=Some(key,diagram,List.drop length pending);
              advance ~check
            | None->match !slices with
              | []->()
              | (key,diagram)::rest->
                pending_groups:=Some(key,diagram,groups);
                slices:=rest;advance ~check in
      let partial ()=if factored then
        Factored (Hashtbl.to_seq result |> Seq.filter_map(fun(key,diagram)->
          Option.map(fun values->values,diagram)key) |> List.of_seq |>
          List.sort(fun(a,_)(b,_)->compare a b))
        else Packed(Hashtbl.find result None) in
      {advance;partial;finished=(fun()-> !slices=[] && !source_groups=[] && Option.is_none !pending_groups && Option.is_none !current);
       committed=(fun()-> !committed);
       increment_cases=List.fold_left(fun n (_,targets)->n+List.length targets)0 groups}


let roots_equal  left right=match left,right with
      | Packed a,Packed b->equals a b
      | Factored a,Factored b->List.length a=List.length b &&
        List.for_all2(fun (x,a)(y,b)->x=y && equals a b)a b
      | _->false


type ('a, 'b) population_context = {
  additive : Symbolic_phase_types.Make(B).additive_counter list;
  and_exists_many : B.VarsSet.t -> B.t -> B.t array -> B.t array;
  can_factor : bool;
  current_encoding : 'a -> Symbolic_phase_types.Make(B).local_encoding;
  existing_encoding : 'b -> 'a option;
  histogram_value : int list -> int -> B.t;
  intersects : B.t -> B.t -> bool;
  make_encoding : check:(unit -> unit) ->
  Symbolic_phase_types.Make(B).local_context ->
    Symbolic_phase_types.Make(B).local_certificate ->
      Symbolic_phase_types.Make(B).local_encoding;
  next_population_variable : int ref;
  persistent_population : bool;
  population_capacity_growths : int ref;
  population_memo_roots_peak : int ref;
  population_memory : (unit -> int) Lazy.t;
  population_memory_limit : int;
  population_memory_stops : int ref;
  population_table_peak : int ref;
  root : Symbolic_phase_types.Make(B).auxiliary_root ref;
  shared_orbits : int ref;
  shift : check:(unit -> unit) ->
  Symbolic_phase_types.Make(B).additive_counter -> Z.t -> B.t -> B.t;
  shift_bits : check:(unit -> unit) -> int list -> Z.t -> Z.t -> B.t -> B.t;
  split : check:(unit -> unit) -> B.t -> (Z.t list * B.t) list;
  symmetry_incomplete_orbits : int ref;
  variable_limit : int;
  variables : B.VarsSet.t ref;
}

let start_population (context : ('a, 'b) population_context) ~check members =
  let {additive; and_exists_many; can_factor; current_encoding; existing_encoding; histogram_value; intersects;
    make_encoding; next_population_variable; persistent_population; population_capacity_growths;
    population_memo_roots_peak; population_memory; population_memory_limit; population_memory_stops;
    population_table_peak; root; shared_orbits; shift; shift_bits; split; symmetry_incomplete_orbits; variable_limit;
    variables} = context in
      let checking=ref check and memory_countdown=ref 0 in
      let stop_memory ()=incr population_memory_stops;raise Population_memory in
      let memory_headroom ()=
        let resident=(Lazy.force population_memory) () in
        let heap=(Gc.quick_stat ()).heap_words*(Sys.word_size/8) in
        let free=population_memory_limit-max resident heap in
        if free<=0 then stop_memory ();
        free in
      let check ()=
        !checking ();
        decr memory_countdown;
        if !memory_countdown<=0 then begin
          ignore(memory_headroom ());memory_countdown:=1024
        end in
      check();
      let members=Array.of_list members in
      let _,first,certificate=members.(0) in
      let counters=first.counters in
      let size=Array.length members and kinds=Array.length certificate.patterns in
      (* The old limits are initial capacities, not rejection thresholds.
         Reserve room for the rest of the solver and account for the keys,
         lists and root references as well as the process's actual memory. *)
      let table_limit=ref 4096 and memo_limit=ref 4096 and roots_limit=ref 16384 in
      let entry_bytes=128+16*kinds+16*List.length counters in
      let ensure_capacity limit needed =
        if needed> !limit then begin
          check();
          let extra=min (max !limit (needed- !limit)) (memory_headroom ()/entry_bytes) in
          if extra<needed- !limit then stop_memory ();
          limit:= !limit+extra;incr population_capacity_growths
        end in
      let memo_roots=ref 0 in
      let reserve_roots count =
        ensure_capacity roots_limit (!memo_roots+count);
        memo_roots:= !memo_roots+count;
        population_memo_roots_peak:=max !population_memo_roots_peak !memo_roots in
      let encodings=Array.map(fun(range,ctx,certificate)->
        match existing_encoding range with Some encoding->current_encoding encoding
        | None->make_encoding ~check ctx certificate)members in
      let supports=Array.mapi(fun i (range,ctx,_)->
        if Option.is_some(existing_encoding range) then encodings.(i).local_mask else ctx.support)members in
      let support=Array.fold_left VarsSet.union VarsSet.empty supports in
      let width=Z.numbits(Z.of_int size) in
      let needed=width*kinds in
      let labelled=Array.fold_left(fun n encoding->n+VarsSet.cardinal encoding.local_mask)0 encodings in
      let block=if not persistent_population || needed>=labelled ||
        !next_population_variable+needed>variable_limit then None else
        let first= !next_population_variable in
        let histogram=Array.init kinds(fun code->List.init width(fun bit->first+code*width+bit)) in
        let population_members=Array.to_list(Array.mapi(fun i (_,ctx,_)->
          {member_original=ctx.private_support;member_encoded=encodings.(i).local_mask;
           member_patterns=encodings.(i).local_patterns})members) in
        Some {population_id=first;histogram;population_members;
          histogram_mask=VarsSet.from_list(Array.to_list histogram |> List.concat)} in
      let zero=List.map(fun _->Z.zero)counters in
      let entries=Array.make kinds None in
      List.iter(fun(reachable,codes)->List.iter(fun code->entries.(code)<-Some reachable)codes)certificate.closures;
      let entry_codes=List.init kinds Fun.id |> List.filter(fun code->Option.is_some entries.(code)) in
      let add table key diagram =
        let previous=Hashtbl.find_opt table key in
        if Option.is_none previous then begin
          let needed=Hashtbl.length table+1 in
          ensure_capacity table_limit needed;
          population_table_peak:=max !population_table_peak needed
        end;
        Hashtbl.replace table key (Option.value ~default:f previous ||| diagram) in
      let target_memo=Hashtbl.create 32 in
      let targets index codes =
        match Hashtbl.find_opt target_memo (index,codes) with
        | Some targets->targets
        | None->
          let table=Hashtbl.create 8 in
          List.iter(fun code->check();
            List.iter(fun(target,delta)->check();add table delta encodings.(index).local_patterns.(target))
              (Option.get entries.(code)))codes;
          let targets=Hashtbl.to_seq table |> List.of_seq in
          ensure_capacity memo_limit (Hashtbl.length target_memo+1);
          reserve_roots (List.length targets);
          Hashtbl.add target_memo (index,codes) targets;
          targets in
      let convolve table left right =
        List.iter(fun(delta,a)->List.iter(fun(change,b)->
          check();
          let sum=List.map2 Z.add delta change in
          if List.exists2(fun c d->Z.gt d c.cap)counters sum then raise Inconclusive;
          add table sum (a &&& b))right)left in
      let histogram_zero=match block with None->t | Some block->
        all(Array.to_list(Array.map(fun bits->histogram_value bits 0)block.histogram)) in
      let histogram_step block table previous codes =
        let options=List.concat_map(fun code->Option.get entries.(code))codes |> List.sort_uniq compare in
        List.iter(fun(delta,root)->List.iter(fun(code,change)->
          check();
          let sum=List.map2 Z.add delta change in
          if List.exists2(fun c d->Z.gt d c.cap)counters sum then raise Inconclusive;
          let next=shift_bits ~check block.histogram.(code) (Z.of_int size) Z.one root in
          add table sum next)options)previous in
      let increment_cases=ref 0 and orbits=ref 0 in
      let closure_memo=Hashtbl.create 32 and product_memo=Hashtbl.create 8 in
      let bounded_memo ~weight memo key compute=
        match Hashtbl.find_opt memo key with
        | Some result->result
        | None->
          check();
          let result=compute () in
          ensure_capacity memo_limit (Hashtbl.length memo+1);
          reserve_roots (weight result);
          Hashtbl.add memo key result;result in
      let choices counts=List.filter_map(fun(code,n)->if n>0 then
        Some(code,List.mapi(fun i count->if i=code then count-1 else count)counts)
        else None)(List.mapi(fun i n->i,n)counts) in
      (* Eliminate each labelled component once per distinct residual BDD.
         Equal histograms merge their outside fibres directly, without
         constructing the labelled permutations of an orbit. *)
      let module Residual=Hashtbl.Make(struct
        type t=int * B.t
        let equal (i,a)(j,b)=i=j && B.equals a b
        let hash=Hashtbl.hash
      end) in
      let residuals=Residual.create 32 in
      let zero_counts=List.init kinds (fun _->0) in
      let entry_patterns=Array.map(fun encoding->
        Array.of_list(List.map(Array.get encoding.original_patterns)entry_codes))encodings in
      let rec histogram_fibres index diagram =
        check();
        if equals diagram f then [] else
        if index=size then [zero_counts,diagram] else
        match Residual.find_opt residuals (index,diagram) with
        | Some fibres->fibres
        | None->
          let projected=and_exists_many supports.(index) diagram entry_patterns.(index) in
          let table=Hashtbl.create 8 in
          List.iteri(fun i code->
            List.iter(fun(counts,outside)->
              check();
              let counts=List.mapi(fun k n->if k=code then n+1 else n)counts in
              add table counts outside)(histogram_fibres (index+1) projected.(i)))entry_codes;
          let fibres=Hashtbl.to_seq table |> List.of_seq in
          ensure_capacity memo_limit (Residual.length residuals+1);
          reserve_roots (1+List.length fibres);
          Residual.add residuals (index,diagram) fibres;fibres in
      let factorials=Array.make (size+1) Z.one in
      for n=1 to size do factorials.(n)<-Z.mul factorials.(n-1) (Z.of_int n) done;
      let multiplicity counts=Z.divexact factorials.(size)
        (List.fold_left(fun product n->Z.mul product factorials.(n))Z.one counts) in
      let rec close_population counts=bounded_memo ~weight:List.length closure_memo counts (fun()->
        let left=List.fold_left (+)0 counts in
        if left=0 then [zero,histogram_zero] else
        let index=size-left in
        let table=Hashtbl.create 8 in
        (match block with
         | None->List.iter(fun(code,rest)->convolve table (targets index [code]) (close_population rest))(choices counts)
         | Some block->
           (* A histogram has no labelled order. Processing one entry type
              at a time avoids branching over permutations of the input. *)
           let code,rest=List.hd(choices counts) in
           histogram_step block table (close_population rest) [code]);
        Hashtbl.to_seq table |> List.of_seq) in
      let rec close_product codes n=bounded_memo ~weight:List.length product_memo (codes,n) (fun()->
        if n=0 then [zero,histogram_zero] else
        let previous=close_product codes (n-1) in
        let table=Hashtbl.create 8 in
        (match block with None->convolve table previous (targets (n-1) codes)
        | Some block->histogram_step block table previous codes);
        Hashtbl.to_seq table |> List.of_seq) in
      let input=match !root with
        | Packed packed when can_factor && counters<>[]->Factored(split ~check packed)
        | input->input in
      let factored,diagrams=match input with
        | Packed packed->false,[None,packed]
        | Factored slices->true,List.map(fun(values,slice)->Some values,slice)slices in
      let result=Hashtbl.create (List.length diagrams) in
      let partial_eligible=Option.is_none block && Array.for_all(fun(range,_,_)->
        Option.is_some(existing_encoding range) ||
        let index=Array.find_index(fun(r,_,_)->r=range)members |> Option.get in
        Option.is_none encodings.(index).recoding)members in
      if partial_eligible then List.iter(fun(key,diagram)->Hashtbl.add result key diagram)diagrams;
      let output key outside (delta,diagram) =
        check();
        let destination,shifted=match key with
          | None->None,List.fold_left2(fun root c amount->shift ~check c amount root)outside counters delta
          | Some values->
            let changes=List.combine counters delta in
            let delta=List.map(fun counter->
              match List.find_opt(fun(c,_)->c.place=counter.place)changes with
              | Some(_,d)->d | None->Z.zero)additive in
            let values=List.map2 Z.add values delta in
            if List.exists2(fun c value->Z.gt value c.cap)additive values then raise Inconclusive;
            Some values,outside in
        add result destination (shifted &&& diagram);
        incr increment_cases in
      let codes_of index diagram =
        let codes=List.filter(fun code->intersects diagram encodings.(index).original_patterns.(code))entry_codes in
        if not(equals diagram (any(List.map(Array.get encodings.(index).original_patterns)codes))) then
          raise Inconclusive;
        codes in
      (* Projection by histogram is an overapproximation only if some
         labelled permutations are absent. The marginal checks establish
         coverage by valid local codes. Equality of exact cardinalities then
         certifies that every projected outside fibre contains its full orbit.
         Neither the check nor extraction needs a labelled orbit BDD. *)
      let unclassified=ref diagrams and pending=ref [] and outputs=ref [] in
      let outside_vars=VarsSet.elements(VarsSet.diff !variables support) in
      let input_vars=VarsSet.elements !variables in
      let count root vars=check();Z.of_string(count_exact vars root) in
      let seen_histograms=Hashtbl.create 32 in
      let rec advance () =
        check();
        match !outputs with
        | (key,outside,target)::rest->output key outside target;outputs:=rest;advance ()
        | []->
          match !pending with
          | (key,counts,outside)::rest->
            let targets=close_population counts in
            if Hashtbl.mem seen_histograms counts then incr shared_orbits
            else begin Hashtbl.add seen_histograms counts ();incr orbits end;
            outputs:=List.map(fun target->key,outside,target)targets;
            pending:=rest;advance ()
          | []->match !unclassified with
            | []->()
            | (key,diagram)::rest->
              let outside=remove_variables support diagram in
              let projection=remove_variables (VarsSet.diff !variables support) diagram in
              let projections=Array.map(fun support_i->remove_variables (VarsSet.diff support support_i)projection)supports in
              let codes=Array.mapi codes_of projections in
              if Array.for_all(fun other->other=codes.(0))codes &&
                 equals diagram (Array.fold_left (&&&) outside projections) then begin
                let targets=close_product codes.(0) size in
                outputs:=List.map(fun target->key,outside,target)targets
              end else begin
                let fibres=histogram_fibres 0 diagram in
                (* Each valid input belongs to exactly one histogram. Its
                   reconstructed full orbit contains the input, so equal
                   cardinalities prove equality, including outside correlations. *)
                let labelled=List.fold_left(fun total (counts,outside)->
                  Z.add total (Z.mul (multiplicity counts) (count outside outside_vars)))Z.zero fibres in
                if not(Z.equal labelled (count diagram input_vars)) then begin
                  incr symmetry_incomplete_orbits;raise Inconclusive
                end;
                pending:=List.map(fun(counts,outside)->key,counts,outside)fibres
              end;
              unclassified:=rest;advance () in
      let population_result ()=if factored then Factored(Hashtbl.to_seq result |> Seq.filter_map(fun(key,diagram)->
        Option.map(fun values->values,diagram)key) |> List.of_seq |> List.sort(fun(a,_)(b,_)->compare a b))
        else Packed(Option.value ~default:f (Hashtbl.find_opt result None)) in
      {population_advance=(fun ~check:new_check->checking:=new_check;advance ());
       population_finished=(fun()-> !unclassified=[] && !outputs=[] && !pending=[]);
       population_result;population_encodings=encodings;population_block=block;
       population_partial=partial_eligible;population_cases=(fun()-> !increment_cases);
       population_orbits=(fun()-> !orbits);
       population_progress=(fun()-> !memo_roots+ !increment_cases+ !orbits+List.length diagrams-List.length !unclassified)}


let population_eligible  (_,ctx,_) =
      ctx.independent && VarsSet.equal ctx.support ctx.private_support


let same_population ~population_eligible ((_,ctx,certificate) as candidate) ((_,peer,other) as member) =
      certificate.class_id=other.class_id && population_eligible candidate && population_eligible member &&
      List.map(fun c->c.place)ctx.counters=List.map(fun c->c.place)peer.counters


type ('a, 'b, 'c, 'd) application_context = {
  application_seconds : float ref;
  commit_full : Symbolic_phase_types.Make(B).local_context ->
  Symbolic_phase_types.Make(B).local_certificate -> bool -> int -> unit;
  current_nodes : 'a option ref;
  diagrams : Symbolic_phase_types.Make(B).auxiliary_root -> 'b;
  existing_encoding : 'c -> 'd option;
  factored_ranges : 'c list ref;
  finish_pending : 'c -> unit;
  increments : int ref;
  install_checkpoint : Symbolic_phase_types.Make(B).auxiliary_root ->
  Symbolic_phase_types.Make(B).auxiliary_root -> unit;
  install_encoding : Symbolic_phase_types.Make(B).local_context ->
  Symbolic_phase_types.Make(B).local_encoding -> unit;
  measure_nodes : 'b -> 'a option;
  model : Symbolic_model.Make(B).model;
  next_population_variable : int ref;
  on_round : int -> unit;
  partial_jobs : int ref;
  peak_slices : int ref;
  persistent_groups : int ref;
  population_budget : (check:(unit -> unit) -> unit) -> bool;
  population_memory_stops : int ref;
  population_partial_fallbacks : int ref;
  population_partial_retained : int ref;
  population_resumes : int ref;
  population_retry_certificates : int ref;
  population_saved_bits : int ref;
  populations : Symbolic_phase_types.Make(B).population_block list ref;
  removed : int ref;
  renew_budget : [ `Proof | `Compaction of float | `Population of float * bool * int | `Application of float * bool ] -> unit;
  retained_images : int ref;
  root : Symbolic_phase_types.Make(B).auxiliary_root ref;
  seconds : float ref;
  start_population : check:(unit -> unit) ->
  ('c * Symbolic_phase_types.Make(B).local_context *
    Symbolic_phase_types.Make(B).local_certificate) list ->
    Symbolic_phase_types.Make(B).population_job;
  symmetry_attempts : int ref;
  symmetry_expired : int ref;
  symmetry_groups : int ref;
  symmetry_inconclusive : int ref;
  symmetry_members : int ref;
  symmetry_orbits : int ref;
  variables : B.VarsSet.t ref;
}

let try_population (context : ('a, 'b, 'c, 'd) application_context) members =
  let {application_seconds; commit_full; current_nodes; diagrams; existing_encoding; factored_ranges; finish_pending;
    increments; install_checkpoint; install_encoding; measure_nodes; model; next_population_variable; on_round;
    partial_jobs; peak_slices; persistent_groups; population_budget; population_memory_stops;
    population_partial_fallbacks; population_partial_retained; population_resumes; population_retry_certificates;
    population_saved_bits; populations; removed; renew_budget; retained_images; root; seconds; start_population;
    symmetry_attempts; symmetry_expired; symmetry_groups; symmetry_inconclusive; symmetry_members; symmetry_orbits;
    variables} = context in
      let started=Unix.gettimeofday() in
      let job=ref None and attempted=ref false and invalid=ref false in
      let memory_blocked=ref false in
      let attempt () =
        let entered=ref false in
        let finished=population_budget(fun ~check->
          entered:=true;attempted:=true;incr symmetry_attempts;
          try
            let current=match !job with
              | Some current->incr population_resumes;current
              | None->let current=start_population ~check members in job:=Some current;current in
            current.population_advance ~check
          with
          | Inconclusive->invalid:=true
          | Population_memory->invalid:=true;memory_blocked:=true;job:=None
          | Out_of_memory | Status.Error(Status.Out_of_memory,_)->
            incr population_memory_stops;
            invalid:=true;memory_blocked:=true;job:=None) in
        if !entered && not finished then incr symmetry_expired;
        finished,!entered in
      let rec resume previous first =
        let finished,entered=attempt () in
        match finished,entered,!job with
        | false,true,Some current when not !invalid && not(current.population_finished ())->
          let progress=current.population_progress () in
          if first || progress>previous then resume progress false else false
        | _->finished in
      let finished=resume 0 true in
      let elapsed=Unix.gettimeofday()-.started in
      application_seconds:= !application_seconds+.elapsed;seconds:= !seconds+.elapsed;
      match !job with
      | Some current when not !invalid && current.population_finished ()->
        let next=current.population_result () and encodings=current.population_encodings in
        install_checkpoint !root next;
        root:=next;current_nodes:=None;
        let factored=match next with Factored slices->peak_slices:=max !peak_slices (List.length slices);true | _->false in
        let gain=ref 0. in
        List.iteri(fun index (range,ctx,certificate)->
          let encoding=encodings.(index) in
          if factored then factored_ranges:=range::!factored_ranges;
          let precompacted=Option.is_some(existing_encoding range) in
          if precompacted then finish_pending range else install_encoding ctx encoding;
          commit_full ctx certificate factored 0;
          let saving=match encoding.recoding with None->0 | Some _ when precompacted->0 | Some _->
            VarsSet.cardinal ctx.private_support-List.length encoding.target_vars in
          gain:= !gain+.float_of_int(List.length ctx.events)/.float_of_int(max 1 (Array.length model.explore_events)) +.
            float_of_int saving/.float_of_int(max 1 (List.length model.vars));
          certificate.application_cost<-Some(elapsed/.float_of_int(List.length members)))members;
        Option.iter(fun block->
          let labelled=List.fold_left(fun mask member->VarsSet.union mask member.member_encoded)
            VarsSet.empty block.population_members in
          let saving=VarsSet.cardinal labelled-VarsSet.cardinal block.histogram_mask in
          variables:=VarsSet.union (VarsSet.diff !variables labelled)block.histogram_mask;
          populations:=block::!populations;
          next_population_variable:=block.population_id+VarsSet.cardinal block.histogram_mask;
          incr persistent_groups;population_saved_bits:= !population_saved_bits+saving;
          removed:= !removed+saving;
          gain:= !gain+.float_of_int saving/.float_of_int(max 1 (List.length model.vars)))current.population_block;
        incr symmetry_groups;symmetry_members:= !symmetry_members+List.length members;
        symmetry_orbits:= !symmetry_orbits+current.population_orbits ();
        if List.exists(fun(_,ctx,_)->ctx.counters<>[])members then increments:= !increments+current.population_cases ();
        renew_budget (`Population (!gain/.max 0.001 elapsed,factored,List.length members));
        on_round model.metrics.rounds;`Applied
      | Some current when current.population_partial && current.population_cases ()>0->
        (* The partial images are reachable and include the input, but they
           do not certify a closed population. Prefer the smaller seed for
           the transitive certificates, and always return every member to
           the application pass. An enlarged labelled seed can be much more
           expensive to close than the original one. *)
        incr population_partial_fallbacks;
        population_retry_certificates:= !population_retry_certificates+List.length members;
        if finished || !invalid then incr symmetry_inconclusive;
        let previous= !root and next=current.population_result () in
        let measure_started=Unix.gettimeofday() in
        let before=match !current_nodes with Some _ as n->n | None->measure_nodes (diagrams previous) in
        let after=match before with Some _->measure_nodes (diagrams next) | None->None in
        let sampling=Unix.gettimeofday()-.measure_started in
        application_seconds:= !application_seconds+.sampling;seconds:= !seconds+.sampling;
        (match before,after with
         | Some before,Some after when after<before->
           install_checkpoint previous next;root:=next;current_nodes:=Some after;
           List.iter(fun(range,_,_)->
             match next with Factored _->factored_ranges:=range::!factored_ranges | _->())members;
           incr partial_jobs;incr population_partial_retained;
           retained_images:= !retained_images+current.population_cases ()
         | _->());
        `Partial
      | _ when !memory_blocked->incr symmetry_inconclusive;`Skipped
      | _->if !attempted then begin
          if finished || !invalid then incr symmetry_inconclusive;
          `Failed
        end else `Skipped
end
