module V = struct
  type t=int
  let compare a b=Int.compare b a
  let equal=Int.equal
  let index x=x
  let pp=Format.pp_print_int
end
module Make (B:Robdds.Intf.S with type var=int) = struct
  open B
  let all=function []->t | xs->conj xs
  let any=function []->f | xs->disj xs
  let eq a b=not' ((a &&& not' b) ||| (not' a &&& b))
  type field={current:int array; next:int array; slot:int option}
  type event={relation:B.t; guard:B.t; overflow:B.t; affected:int list; level:int; id:string}
  type model={net:Petri.t;config:Config.t;fields:field array;vars:int list;domain:B.t;initial:B.t;events:event array;global:B.t Lazy.t}
  let le bits constant =
    if Z.sign constant<0 then f
    else if Z.numbits constant>Array.length bits then t
    else
      let less=ref f and equal=ref t in
      for i=Array.length bits-1 downto 0 do
        let bit=asserttrue bits.(i) in
        if Z.testbit constant i then less:= !less ||| (!equal &&& not' bit);
        equal:= !equal &&& (if Z.testbit constant i then bit else not' bit)
      done; !less ||| !equal
  let value config bits n =
    if config.Config.encoding="one-hot" then
      if Z.sign n<0 || not(Z.fits_int n) || Z.to_int n>=Array.length bits then f
      else all(Array.to_list(Array.mapi(fun i v->assertvar v (i=Z.to_int n)) bits))
    else if Z.sign n<0 || Z.numbits n>Array.length bits then f
    else Array.to_list(Array.mapi(fun i v->assertvar v (Z.testbit n i)) bits) |> all
  let at_most config bits n =
    if config.Config.encoding="binary" then le bits n
    else Array.to_list(Array.mapi(fun i v->if Z.leq (Z.of_int i) n then asserttrue v else f) bits) |> any
  let compile net config =
    let compressed=config.Config.encoding="nupn" in
    if compressed && not(Z.equal config.bound Z.one) then Status.fail Unsupported "NUPN encoding requires bound 1";
    let groups=if compressed then Nupn.groups ~certificate:true net else
      Array.to_list(Array.init (Array.length net.Petri.places) (fun i->[|i|])) in
    let width_z group=if compressed then Z.of_int(max 1 (Z.numbits(Z.of_int(Array.length group)))) else
      if config.encoding="binary" then Z.of_int(max 1 (Z.numbits config.bound)) else Z.succ config.bound in
    let required=List.fold_left(fun n g->Z.add n (Z.mul (Z.of_int 2) (width_z g))) Z.zero groups in
    if Z.gt required (Z.of_int 256) then Status.fail Unsupported ("C68MT capacity exceeded: requires "^Z.to_string required^" variables, maximum 256");
    let width group=Z.to_int(width_z group) in
    let groups=Array.of_list groups in
    let degree group=Array.fold_left(fun n (tr:Petri.transition)->
      if Array.exists(fun i->Z.sign tr.pre.(i)<>0 || Z.sign tr.post.(i)<>0)group then n+1 else n) 0 net.transitions in
    if config.order="nupn" && not compressed then begin
      let ids=Nupn.groups net |> List.concat_map Array.to_list |> Array.of_list in
      Array.iteri(fun i p->groups.(i)<-[|p|]) ids
    end else if config.order="interaction" || config.order="hybrid" then
      Array.sort(fun a b->let c=Int.compare(degree b)(degree a) in if c=0 then Int.compare a.(0) b.(0) else c) groups;
    if config.order="leaf-6" || config.order="hybrid" then begin
      (* Pack small, strongly interacting fields into six-variable leaf blocks. *)
      let coupling a b=Array.fold_left(fun n (tr:Petri.transition)->
        let touches group=Array.exists(fun i->Z.sign tr.pre.(i)<>0 || Z.sign tr.post.(i)<>0)group in
        if touches a && touches b then n+1 else n) 0 net.transitions in
      let remaining=ref(Array.to_list groups) and result=ref [] in
      while !remaining<>[] do
        let seed=List.hd !remaining in remaining:=List.tl !remaining;
        let block=ref[seed] and used=ref(2*width seed) in
        let continue=ref true in
        while !continue do
          let candidates=List.filter(fun g-> !used+2*width g<=6) !remaining in
          match candidates with
          | []->continue:=false
          | xs->
            let score g=List.fold_left(fun n h->n+coupling g h) 0 !block in
            let best=List.fold_left(fun best g->if score g>score best then g else best)(List.hd xs)(List.tl xs) in
            remaining:=List.filter(fun g->g!=best) !remaining;
            block:= !block @ [best];used:= !used+2*width best
        done;
        result:= !result @ !block
      done;
      Array.blit (Array.of_list !result) 0 groups 0 (Array.length groups)
    end;
    let fields=Array.make (Array.length net.places) {current=[||];next=[||];slot=None} in
    let offset=ref 0 in
    Array.iter(fun group->let w=width group in
      let current=Array.init w(fun b->2*(!offset+b)) and next=Array.init w(fun b->2*(!offset+b)+1) in
      Array.iteri(fun slot i->fields.(i)<-{current;next;slot=if compressed then Some(slot+1) else None})group;
      offset:= !offset+w)groups;
    let vars=Array.to_list fields |> List.concat_map(fun x->Array.to_list x.current) |> List.sort_uniq Int.compare in
    let base_config=if compressed then {config with encoding="binary"} else config in
    let place_value fld bits n=match fld.slot with
      | None->value config bits n
      | Some slot->let occupied=value base_config bits (Z.of_int slot) in
        if Z.equal n Z.zero then not' occupied else if Z.equal n Z.one then occupied else f in
    let place_at_most fld n=match fld.slot with
      | None->at_most config fld.current n
      | Some _->if Z.sign n<0 then f else if Z.equal n Z.zero then place_value fld fld.current Z.zero else t in
    let field_domain bits=if config.encoding="binary" then le bits config.bound else
      (* Exactly one bit; pairwise exclusion avoids auxiliary variables. *)
      any (Array.to_list(Array.mapi(fun i _->all(Array.to_list(Array.mapi(fun j v->assertvar v (i=j)) bits))) bits)) in
    let domain=if compressed then all(Array.to_list(Array.map(fun group->le fields.(group.(0)).current (Z.of_int(Array.length group)))groups))
      else all(Array.to_list(Array.map(fun x->field_domain x.current) fields)) in
    let initial=domain &&& all(Array.to_list(Array.mapi(fun i fld->place_value fld fld.current net.places.(i).initial) fields)) in
    if Array.exists(fun (p:Petri.place)->Z.gt p.initial config.bound) net.places then Status.fail Bound_exceeded "initial marking exceeds bound";
    let events=Array.map(fun (tr:Petri.transition)->
      let guard=all(Array.to_list(Array.mapi(fun i fld->not'(place_at_most fld (Z.pred tr.pre.(i)))) fields)) in
      let affected=ref [] and updates=ref [] and overflow=ref [] and level=ref 0 in
      Array.iteri(fun i fld->
        let delta=Z.sub tr.post.(i) tr.pre.(i) in
        if Z.sign delta>0 then overflow:=not'(place_at_most fld (Z.sub config.bound delta))::!overflow;
        let group_changed=compressed && Array.exists(fun j->not(Z.equal tr.pre.(j) tr.post.(j)))
          (Array.find_opt(fun group->Array.exists((=)i)group) groups |> Option.get) in
        if Z.sign delta<>0 || group_changed then begin
          affected:=i::!affected;level:=max !level (Array.fold_left max 0 fld.current);
          let update=if compressed then
            let old=place_value fld fld.current Z.one and next=place_value fld fld.next Z.one in
            if Z.equal delta Z.zero then eq old next
            else if Z.equal delta Z.one then not' old &&& next
            else if Z.equal delta Z.minus_one then old &&& not' next
            else f
          else if config.encoding="one-hot" then
            any(List.init (Array.length fld.current)(fun n->let output=Z.add(Z.of_int n) delta in
              if Z.sign output<0 || Z.gt output config.bound then f else asserttrue fld.current.(n) &&& value config fld.next output))
          else begin
            (* Addition modulo 2^width, guarded separately against overflow/underflow. *)
            let constant=Z.extract delta 0 (Array.length fld.current) and carry=ref f in
            all(Array.to_list(Array.mapi(fun b x->
              let a=asserttrue x and k=Z.testbit constant b in
              let sum=if k then eq a !carry else not'(eq a !carry) in
              let nextcarry=if k then a ||| !carry else a &&& !carry in
              carry:=nextcarry;eq (asserttrue fld.next.(b)) sum) fld.current))
          end in updates:=update::!updates
        end) fields;
      let overflow=guard &&& any !overflow in
      if compressed then Array.iter(fun group->if Array.exists(fun i->List.mem i !affected)group then
        updates:=le fields.(group.(0)).next (Z.of_int(Array.length group))::!updates)groups;
      {id=tr.id;guard;overflow;relation=guard &&& not' overflow &&& all !updates;affected= !affected;level= !level}
    ) net.transitions in
    let full_relation e=e.relation &&& all(Array.to_list(Array.mapi(fun i fld->
      if List.mem i e.affected then t else all(List.map2 equal_var (Array.to_list fld.current) (Array.to_list fld.next)))fields)) in
    let global=lazy(any(Array.to_list(Array.map full_relation events))) in
    {net;config;fields;vars;domain;initial;events;global}
  let full_relation model e=e.relation &&& all(Array.to_list(Array.mapi(fun i fld->
    if List.mem i e.affected then t else all(List.map2 equal_var (Array.to_list fld.current) (Array.to_list fld.next)))model.fields))
  let full_image model relation states =
    let pairs=Array.to_list model.fields |> List.concat_map(fun fld->List.combine (Array.to_list fld.next) (Array.to_list fld.current)) in
    rename_variables (VarsMap.from_list pairs) (and_exists (VarsSet.from_list model.vars) states relation)
  let full_preimage model relation states =
    let pairs=Array.to_list model.fields |> List.concat_map(fun fld->List.combine (Array.to_list fld.current) (Array.to_list fld.next)) in
    and_exists (VarsSet.from_list(List.map snd pairs)) relation (rename_variables (VarsMap.from_list pairs) states)
  let image model event states =
    if model.config.relation="partitioned" then full_image model (full_relation model event) states else
    let cur=List.concat_map(fun i->Array.to_list model.fields.(i).current) event.affected in
    let pairs=List.concat_map(fun i->List.combine (Array.to_list model.fields.(i).next) (Array.to_list model.fields.(i).current)) event.affected in
    let out=and_exists (VarsSet.from_list cur) states event.relation in
    rename_variables (VarsMap.from_list pairs) out
  let preimage model event states =
    if model.config.relation="partitioned" then full_preimage model (full_relation model event) states else
    let pairs=List.concat_map(fun i->List.combine (Array.to_list model.fields.(i).current) (Array.to_list model.fields.(i).next)) event.affected in
    let next=List.concat_map(fun i->Array.to_list model.fields.(i).next) event.affected in
    and_exists (VarsSet.from_list next) event.relation (rename_variables(VarsMap.from_list pairs) states)
  let grouped group fn events =
    let rec loop acc batch n = function
      | []->any(List.rev(if batch=[] then acc else any batch::acc))
      | x::xs->let batch=fn x::batch in
        if n+1=group then loop(any batch::acc) [] 0 xs else loop acc batch (n+1) xs in
    loop [] [] 0 events
  let post model states=
    let states=states &&& model.domain in
    model.domain &&& (if model.config.relation="global" then full_image model (Lazy.force model.global) states else grouped model.config.group (fun e->image model e states) (Array.to_list model.events))
  let pre model states=
    let states=states &&& model.domain in
    model.domain &&& (if model.config.relation="global" then full_preimage model (Lazy.force model.global) states else grouped model.config.group (fun e->preimage model e states) (Array.to_list model.events))
  let deadlocks model reached=reached &&& not'(any(Array.to_list(Array.map(fun e->e.guard) model.events)))
  let check_overflow model states =
    if not(equals f (states &&& any(Array.to_list(Array.map(fun e->e.overflow) model.events)))) then Status.fail Bound_exceeded "enabled firing leaves the encoded domain"
  let explore ?(check=(fun()->())) model =
    if model.config.strategy="saturation" then begin
      (* Recursive local fixed points: close lower levels before and after each
         application of transitions whose highest changed field is this level. *)
      let levels=Array.to_list model.events |> List.map(fun e->e.level) |> List.sort_uniq Int.compare |> Array.of_list in
      let buckets=Array.map(fun level->Array.to_list model.events |> List.filter(fun e->e.level=level)) levels in
      let rec saturate k states =
        check();check_overflow model states;
        if k<0 then states else
        let lower=saturate (k-1) states in
        let next=lower ||| grouped model.config.group (fun e->image model e lower) buckets.(k) in
        if equals lower next then lower else saturate k next in
      saturate (Array.length levels-1) model.initial
    end else begin
      let reached=ref model.initial and frontier=ref model.initial in
      while not(equals !frontier f) do
        check();check_overflow model !frontier;
        let source=if model.config.strategy="bfs-reached" then !reached else !frontier in
        let next=post model source &&& not' !reached in
        reached:= !reached ||| next;frontier:=next
      done; !reached
    end
  let marking model marking=model.domain &&& all(Array.to_list(Array.mapi(fun i fld->
    match fld.slot with None->value model.config fld.current marking.(i)
    | Some slot->let occupied=value {model.config with encoding="binary"} fld.current (Z.of_int slot) in
      if Z.equal marking.(i) Z.zero then not' occupied else if Z.equal marking.(i) Z.one then occupied else f) model.fields))
  let decode model assignment=Array.map(fun fld->
    if fld.slot<>None then
      let code=Array.fold_left(fun n (b,v)->if assignment v then Z.add n (Z.shift_left Z.one b) else n) Z.zero (Array.mapi(fun b v->b,v)fld.current) in
      if Z.equal code (Z.of_int(Option.get fld.slot)) then Z.one else Z.zero
    else if model.config.encoding="one-hot" then
      let result=ref Z.zero in Array.iteri(fun i v->if assignment v then result:=Z.of_int i) fld.current; !result
    else Array.fold_left(fun n (b,v)->if assignment v then Z.add n (Z.shift_left Z.one b) else n) Z.zero (Array.mapi(fun b v->b,v) fld.current)) model.fields
  let witness ?(check=(fun()->())) model ~reached ~target =
    if equals target f then None else begin
      let pick set =
        let exception Found of Z.t array in
        try iter(fun bindings->raise(Found(decode model(fun v->List.assoc v bindings)))) model.vars set;
          Status.fail Internal_error "empty witness layer"
        with Found marking->marking in
      let layers=ref[target] and frontier=ref target and seen=ref target in
      while equals f (!frontier &&& model.initial) do
        check();let next=pre model !frontier &&& reached &&& not' !seen in
        if equals next f then Status.fail Internal_error "target has no reachable witness";
        seen:= !seen ||| next;frontier:=next;layers:=next::!layers
      done;
      let current=ref(Petri.initial model.net) and trace=ref [] and markings=ref[Petri.initial model.net] in
      List.iter(fun layer->
        check();let source=marking model !current in
        let event=Array.find_opt(fun event->not(equals f (image model event source &&& layer)))model.events in
        let event=match event with Some e->e | None->Status.fail Internal_error "broken witness layer" in
        let next=pick(image model event source &&& layer) in
        let exact=Petri.fire (Petri.transition model.net event.id) !current in
        if exact<>next then Status.fail Internal_error "witness firing mismatch";
        current:=next;trace:=event.id::!trace;markings:=next::!markings
      )(List.tl !layers);
      Some(List.rev !trace,List.rev !markings)
    end

end
