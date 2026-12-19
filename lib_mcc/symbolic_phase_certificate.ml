module Make (B : Robdds.Intf.S with type var = int) = struct
  open B
  open Symbolic_model.Make(B)
  open Symbolic_arithmetic.Make(B)
  open Symbolic_image.Make(B)
  open Symbolic_explore.Make(B)
  open Symbolic_phase_types.Make(B)
let context ~active ~additive_mask ~component_counters ~independent ~(model:model) ~project_seed ~shared_read_only
  ~(transitions:(string,Petri.transition) Hashtbl.t) ~check ~force_dependent events support =
      check();
      let counters=component_counters support in
      let support=VarsSet.diff support additive_mask in
      let increment event=
        let tr=Hashtbl.find transitions event.id in
        List.map(fun c->Reduction.counter_delta c.counter (Petri.delta tr c.place))counters in
      let events=List.map(fun event->event,increment event)events in
      let local_vars=VarsSet.elements support |> List.sort Int.compare in
      let outside=VarsSet.diff active support in
      let independent=not force_dependent && independent support in
      let private_support=if independent then VarsSet.diff support shared_read_only else support in
      (* Shared read-only fields remain part of the certificate and are
         never recoded. Independent projections retain their entry set. *)
      let seed=if independent then remove_variables outside model.initial
        else project_seed ~check support in
      (* Verify the guard/overflow dependency as well as the structural
         support. Relational updates only use the changed stored fields. *)
      List.iter(fun (event,_)->check();
        if not(equals event.guard (remove_variables outside event.guard)) ||
           not(equals event.overflow (remove_variables outside event.overflow)) then
          raise Inconclusive)events;
      {support;local_vars;independent;private_support;counters;events;seed}


let signature ~additive_mask ~allocated ~(model:model) ~variable_limit ~check ctx =
      let width=List.length ctx.local_vars in
      let positions=List.mapi(fun i v->v,i)ctx.local_vars in
      let rename=VarsMap.from_list positions in
      let outside=VarsSet.diff allocated ctx.support in
      let normalize diagram=
        if not(equals diagram (remove_variables outside diagram)) then raise Inconclusive;
        rename_variables rename diagram in
      let events=List.map(fun(event,increment)->
        check();
        let written=List.filter(fun v->VarsSet.mem v ctx.support)event.write_set
          |> List.sort_uniq Int.compare in
        let writes=List.map(fun v->VarsMap.find v rename)written in
        let predicates=match event.update with
          | Simple update->
            [normalize update.condition;
             normalize (remove_variables additive_mask update.assigned)]
          | _->
            let first=model.required_variables in
            if first+List.length written>variable_limit then raise Inconclusive;
            let copies=List.mapi(fun i v->v,first+i)written in
            let identity=all(List.map(fun(v,w)->equal_var v w)copies) in
            let relation=remove_variables additive_mask (image model event identity) in
            if not(equals relation (remove_variables outside relation)) then raise Inconclusive;
            let renaming=VarsMap.from_list(positions@List.mapi(fun i (_,v)->v,width+i)copies) in
            [rename_variables renaming relation] in
        {writes;increment;predicates=normalize event.guard::normalize event.overflow::predicates})ctx.events in
      normalize ctx.seed,events


let same_signature  (seed,events) (other,peers) =
      let same a b=a.writes=b.writes && a.increment=b.increment &&
        List.length a.predicates=List.length b.predicates && List.for_all2 equals a.predicates b.predicates in
      let rec match_events events peers=match events with
        | []->peers=[]
        | event::rest->
          match List.find_index(same event)peers with
          | None->false
          | Some i->match_events rest (List.filteri(fun j _->i<>j)peers) in
      equals seed other && match_events events peers


let discover ~additive_mask ~intersects ~(model:model) ~next_certificate ~check ctx =
      let {local_vars;counters;events;seed;_}=ctx in
      let zero=List.map(fun _->Z.zero)counters in
      let cube bindings=all(List.map(fun(v,value)->assertvar v value)bindings) in
      let vertices=Hashtbl.create 32 and nodes=Hashtbl.create 32 in
      let queue=Queue.create () in
      let intern bindings=
        check();
        let bindings=List.sort compare bindings in
        match Hashtbl.find_opt vertices bindings with
        | Some code->code
        | None->
          let code=Hashtbl.length vertices in
          if code>=4096 then raise Inconclusive;
          Hashtbl.add vertices bindings code;
          Hashtbl.add nodes code (bindings,cube bindings,[]);
          Queue.add code queue;
          code in
        let entries=ref [] in
        iter(fun bindings->entries:=intern bindings::!entries)local_vars seed;
        if !entries=[] then raise Inconclusive;
        let enabled=Hashtbl.create (List.length events) in
        while not(Queue.is_empty queue) do
          check();
          let code=Queue.take queue in
          let bindings,source,_=Hashtbl.find nodes code in
          let edges=List.concat_map(fun (event,increment)->
            check();
            if intersects source event.overflow then raise Inconclusive;
            if not(intersects source event.guard) then [] else begin
              let successor=remove_variables additive_mask (image model event source) in
              let targets=ref [] in
              iter(fun bindings->targets:=(intern bindings,increment)::!targets)local_vars successor;
              if !targets<>[] then Hashtbl.replace enabled event.id ();
              !targets
            end)events |> List.sort_uniq compare in
          Hashtbl.replace nodes code (bindings,source,edges)
        done;
        let size=Hashtbl.length nodes in
        let graph=Array.init size (Hashtbl.find nodes) in
        let groups=Hashtbl.create 16 in
        List.iter(fun entry->
          let seen=Hashtbl.create size and pending=Queue.create () in
          let add ((_,delta) as state)=
            if List.exists2(fun c d->Z.gt d c.cap)counters delta then raise Inconclusive;
            if not(Hashtbl.mem seen state) then begin
              if Hashtbl.length seen>=4096 then raise Inconclusive;
              Hashtbl.add seen state ();Queue.add state pending
            end in
          add(entry,zero);
          while not(Queue.is_empty pending) do
            check();let code,delta=Queue.take pending in
            let _,_,edges=graph.(code) in
            List.iter(fun(target,change)->add(target,List.map2 Z.add delta change))edges
          done;
          let reachable=Hashtbl.to_seq_keys seen |> List.of_seq |> List.sort compare in
          let previous=Option.value ~default:[] (Hashtbl.find_opt groups reachable) in
          Hashtbl.replace groups reachable (entry::previous))!entries;
        let terminal=Array.fold_left(fun total (code,(_,_,edges))->
          if List.for_all(fun(target,delta)->target=code && delta=zero)edges then total+1 else total)0
          (Array.mapi(fun code node->code,node)graph) in
        let class_id= !next_certificate in incr next_certificate;
        {class_id;patterns=Array.map(fun(bindings,_,_)->List.map snd bindings)graph;
         edges=Array.map(fun(_,_,edges)->edges)graph;
         closures=Hashtbl.to_seq groups |> List.of_seq |> List.sort compare;
         terminal;pruned=List.length events-Hashtbl.length enabled;
         complexity=Hashtbl.fold(fun targets _ total->total+1+List.length targets)groups 0;
         application_cost=None;application_gain=None}


let event_signature ~(transitions:(string,Petri.transition) Hashtbl.t) map events=
      let arcs arcs=List.map(fun(p,w)->map p,w)arcs |> List.sort compare in
      List.map(fun event->
        let tr=Hashtbl.find transitions event.id in arcs tr.pre,arcs tr.post)events |> List.sort compare


let register_symmetry ~check ~links ~place_count ~sources range ctx certificate =
      if ctx.independent && Hashtbl.mem links range && not(Hashtbl.mem sources range) then begin
        let identity=Array.init place_count Fun.id in
        let seen=Hashtbl.create 32 and queue=Queue.create () in
        Hashtbl.add seen range ();Queue.add (range,identity) queue;
        while not(Queue.is_empty queue) do
          check();
          let current,map=Queue.take queue in
          List.iter(fun(peer,permutation)->
            if not(Hashtbl.mem seen peer) then begin
              let composed=Array.map(Array.get permutation)map in
              Hashtbl.add seen peer ();
              if not(Hashtbl.mem sources peer) then Hashtbl.add sources peer (ctx,certificate,composed);
              Queue.add(peer,composed)queue
            end)(Option.value ~default:[](Hashtbl.find_opt links current))
        done
      end


let transport ~active ~additive_mask ~fixed ~intersects ~(model:model) ~permutation_attempts ~permutation_hits ~place_count ~check source certificate target permutation =
      incr permutation_attempts;
      if not(source.independent && target.independent) || not(Config.local_relation model.config) ||
         model.config.encoding<>"binary" then raise Inconclusive;
      let reduction=match model.reduction with Some r->r | None->raise Inconclusive in
      let groups=Reduction.groups reduction and counters=Reduction.counters reduction in
      let group_of=Array.make place_count (-1) in
      Array.iteri(fun i group->Array.iter(fun p->group_of.(p)<-i)group.Reduction.places)groups;
      let counter_key map c=map c.place,c.cap,c.counter.Reduction.step,c.counter.residue in
      if List.map(counter_key (Array.get permutation))source.counters<>
         List.map(counter_key Fun.id)target.counters then raise Inconclusive;
      let members g=Array.to_list g.Reduction.places |> List.sort Int.compare in
      let local_bits group=Array.to_list model.fields.(group.Reduction.places.(0)).current in
      let cover_source=ref VarsSet.empty and cover_target=ref VarsSet.empty in
      let transfers=Array.to_list groups |> List.filter_map(fun group->
        check();
        let original=local_bits group in
        let source_bits=VarsSet.inter active (VarsSet.from_list original) in
        if VarsSet.disjoint source_bits source.support then None else begin
          let peer=group_of.(permutation.(group.places.(0))) in
          if peer<0 then raise Inconclusive;
          let peer=groups.(peer) in
          let destination=local_bits peer in
          let target_bits=VarsSet.inter active (VarsSet.from_list destination) in
          if not(VarsSet.subset source_bits source.support && VarsSet.subset target_bits target.support) ||
             group.kind<>peer.kind || group.exact<>peer.exact ||
             (List.map(Array.get permutation)(members group) |> List.sort Int.compare)<>members peer ||
             not(List.for_all(fun v->VarsSet.mem v source_bits || VarsMap.mem v fixed)original) ||
             not(List.for_all(fun v->VarsSet.mem v target_bits || VarsMap.mem v fixed)destination)
          then raise Inconclusive;
          cover_source:=VarsSet.union !cover_source source_bits;
          cover_target:=VarsSet.union !cover_target target_bits;
          let map_code=match group.kind with
            | Reduction.Counter->
              let a=counters.(group.places.(0)) and b=counters.(peer.places.(0)) in
              if not(Z.equal a.step b.step && Z.equal a.residue b.residue) then raise Inconclusive;
              Fun.id
            | Reduction.Exclusive->
              let offset=if group.exact then 0 else 1 in
              let codes=Array.map(fun p->
                match Array.find_index((=)permutation.(p))peer.places with
                | Some i->Z.of_int(i+offset) | None->raise Inconclusive)group.places in
              fun code->
                if offset=1 && Z.equal code Z.zero then Z.zero else
                let index=Z.sub code (Z.of_int offset) in
                if Z.sign index<0 || Z.geq index (Z.of_int(Array.length codes)) then raise Inconclusive;
                codes.(Z.to_int index) in
          Some(original,destination,map_code)
        end) in
      if not(VarsSet.equal !cover_source source.support && VarsSet.equal !cover_target target.support) then
        raise Inconclusive;
      let patterns=Array.map(fun pattern->
        check();
        let bindings=VarsMap.from_list(List.combine source.local_vars pattern) in
        let mapped=List.fold_left(fun mapped (original,destination,map_code)->
          let _,code=List.fold_left(fun(bit,code)v->
            let value=match VarsMap.find_opt v bindings with Some value->value | None->VarsMap.find v fixed in
            bit+1,(if value then Z.logor code (Z.shift_left Z.one bit) else code))(0,Z.zero)original in
          let code=map_code code in
          if Z.numbits code>List.length destination then raise Inconclusive;
          List.fold_left(fun mapped (bit,v)->
            let value=Z.testbit code bit in
            if VarsSet.mem v target.support then VarsMap.add v value mapped
            else if VarsMap.find v fixed=value then mapped else raise Inconclusive)
            mapped (List.mapi(fun bit v->bit,v)destination))VarsMap.empty transfers in
        List.map(fun v->VarsMap.find v mapped)target.local_vars)certificate.patterns in
      if List.length(List.sort_uniq compare (Array.to_list patterns))<>Array.length patterns then raise Inconclusive;
      let cubes=Array.map(fun pattern->all(List.map2 assertvar target.local_vars pattern))patterns in
      let entries=List.concat_map snd certificate.closures in
      if not(equals target.seed (any(List.map(Array.get cubes)entries))) then raise Inconclusive;
      (* The permutation transports the original firings. Check the stored
         one-step images as well, since phase-specific encodings can choose
         different exclusive codes or discard fixed bits. This avoids
         repeating local graph enumeration and weighted transitive closure. *)
      let add table delta root =
        let previous=Option.value ~default:f (Hashtbl.find_opt table delta) in
        Hashtbl.replace table delta (previous ||| root) in
      let enabled=Hashtbl.create (List.length target.events) in
      Array.iteri(fun i cube->
        check();
        let expected=Hashtbl.create 8 and actual=Hashtbl.create 8 in
        List.iter(fun(code,delta)->add expected delta cubes.(code))certificate.edges.(i);
        List.iter(fun(event,delta)->
          check();
          if intersects cube event.overflow then raise Inconclusive;
          if intersects cube event.guard then begin
            let successor=remove_variables additive_mask (image model event cube) in
            if not(equals successor f) then begin
              Hashtbl.replace enabled event.id ();add actual delta successor
            end
          end)target.events;
        if Hashtbl.length expected<>Hashtbl.length actual ||
           not(Hashtbl.fold(fun delta diagram valid->valid &&
             match Hashtbl.find_opt actual delta with Some actual->equals actual diagram | None->false)expected true)
        then raise Inconclusive)cubes;
      incr permutation_hits;
      {certificate with patterns;pruned=List.length target.events-Hashtbl.length enabled}


let prove ~cache ~context ~discover ~same_signature ~shape ~shapes ~signature ~sources ~transport ~check ~force_dependent range events support =
      let ctx=context ~check ~force_dependent events support in
      let transported=if force_dependent then None else
        Option.bind(Hashtbl.find_opt sources range)(fun(source,certificate,permutation)->
          try Some(transport ~check source certificate ctx permutation) with Inconclusive->None) in
      match transported with
      | Some certificate->ctx,certificate,true
      | None->
        let key=shape events support in
        let previous=Option.value ~default:[] (Hashtbl.find_opt cache key) in
        let share=Hashtbl.find shapes key>1 || previous<>[] in
        let signature=if not share then None else try Some(signature ~check ctx) with
          | Inconclusive->None
          | Invalid_argument message when message="Table: invalid variable renaming"->None in
        let certificate,hit=match Option.bind signature (fun sign->
          List.find_opt(fun(other,_)->check();same_signature sign other)previous) with
          | Some(_,certificate)->certificate,true
          | None->
            let certificate=discover ~check ctx in
            Option.iter(fun sign->Hashtbl.replace cache key ((sign,certificate)::previous))signature;
            certificate,false in
        ctx,certificate,hit


let make_encoding ~and_exists_many ~restore_check ~check ctx certificate =
        let {private_support;local_vars;independent;_}=ctx in
        let cube bindings=all(List.map(fun(v,value)->assertvar v value)bindings) in
        let bindings=Array.map(List.combine local_vars)certificate.patterns in
        let old=Array.map cube bindings in
        let size=Array.length old in
        let private_vars=List.filter(fun v->VarsSet.mem v private_support)local_vars in
        let private_codes,width=
          if not independent then [||],List.length private_vars
          else if List.length private_vars=List.length local_vars then
            Array.init size Fun.id,Z.numbits(Z.of_int(size-1))
          else
            let codes=Hashtbl.create size in
            let private_codes=Array.map(fun bindings->
              check();
              let pattern=List.filter_map(fun(v,value)->
                if VarsSet.mem v private_support then Some value else None)bindings in
              match Hashtbl.find_opt codes pattern with
              | Some code->code
              | None->let code=Hashtbl.length codes in Hashtbl.add codes pattern code;code)bindings in
            private_codes,Z.numbits(Z.of_int(Hashtbl.length codes-1)) in
        let compact=independent && width<List.length private_vars in
        let target_vars=if compact then List.take width private_vars else private_vars in
        let targets=if not compact then old else
          Array.mapi(fun i bindings->
            let shared=List.filter(fun(v,_)->not(VarsSet.mem v private_support))bindings in
            let code=Z.of_int private_codes.(i) in
            cube(shared@List.mapi(fun bit v->v,Z.testbit code bit)target_vars))bindings in
        let local_mask=VarsSet.from_list target_vars in
        let remap ~check mask source target root=
          check();
          let projected=and_exists_many mask root source in
          Array.fold_left(fun result (code,base)->
            check();result ||| (base &&& target.(code)))f
            (Array.mapi(fun code base->code,base)projected) in
        let recoding,encode_seed=if not compact then None,None else
          let encode_seed ~check root=remap ~check private_support old targets root in
          let encode root=if equals root (remove_variables private_support root) then root
            else encode_seed ~check:restore_check root in
          let decode root=remap ~check:restore_check local_mask targets old root in
          Some(decode,encode),Some encode_seed in
        {original_patterns=old;local_patterns=targets;local_mask;target_vars;recoding;encode_seed}
end
