(* A monotonically advancing control token bounds where an initially empty
   place can become marked. Phase 0 denotes the absence of the token. *)
type t = { group : int; zeros : int list array; sources : int option array }

let detect ~check (net:Petri.t) reduction =
  let groups=Reduction.groups reduction in
  let disabled=Reduction.disabled_transitions reduction in
  let exception Unsuitable in
  Array.find_map Fun.id (Array.mapi(fun group (control:Reduction.group)->
    let size=Array.length control.places in
    if control.kind<>Reduction.Exclusive || size<3 || size>48 then None else
    try
      let n=size+1 in
      let index=Array.make (Array.length net.places) 0 in
      Array.iteri(fun i p->index.(p)<-i+1)control.places;
      let phase arcs =
        List.fold_left(fun phase (p,w)->
          if index.(p)=0 then phase else
          if phase<>0 || not(Z.equal w Z.one) then raise Unsuitable
          else index.(p))0 arcs in
      let reachable=Array.make_matrix n n false in
      let producers=Array.make (Array.length net.places) [] in
      let sources=Array.make (Array.length net.transitions) None in
      Array.iteri(fun i (event:Petri.transition)->
        check();
        if not disabled.(i) then begin
          let src=phase event.pre and dst=phase event.post in
          if src=0 && dst<>0 then raise Unsuitable;
          if src<>0 then sources.(i)<-Some src;
          if src<>dst then reachable.(src).(dst)<-true;
          List.iter(fun (p,delta)->
            if index.(p)=0 && Z.sign delta>0 then
              producers.(p)<-(if src=0 then None else Some dst)::producers.(p))event.delta
        end)net.transitions;
      for via=0 to n-1 do
        check();
        for src=0 to n-1 do
          if reachable.(src).(via) then
            for dst=0 to n-1 do
              if reachable.(via).(dst) then reachable.(src).(dst)<-true
            done
        done
      done;
      if Array.exists Fun.id (Array.init n(fun i->reachable.(i).(i))) then raise Unsuitable;
      let zeros=Array.init n(fun phase->
        Array.to_list(Array.mapi(fun p (place:Petri.place)->
          if index.(p)=0 && Z.equal place.initial Z.zero &&
             producers.(p)<>[] &&
             List.for_all(function None->false | Some dst->dst<>phase && not reachable.(dst).(phase))producers.(p)
          then Some p else None)net.places) |> List.filter_map Fun.id) in
      if Array.for_all ((=)[]) zeros then None else Some {group;zeros;sources}
    with Unsuitable->None)groups)
