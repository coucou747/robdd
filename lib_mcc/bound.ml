type violation = { place:int; previous:Z.t; required:Z.t; certified:bool }
type witness = { transition:string; variables:int option; violations:violation list }
exception Overflow of witness

(* These are encoding floors, not asserted upper bounds. A verified place
   orbit has equal reachable maxima, so every member can reuse the same
   increased floor. Record which members were raised by symmetry alone. *)
let expand_floors ~check ~orbit floors violations =
  let next=Array.copy floors in
  let direct=Array.make (Array.length floors) false in
  List.iter(fun violation->
    check();
    if violation.certified then Status.fail Internal_error "certified place bound was exceeded";
    let target=Z.max violation.required (Z.max Z.one (Z.mul violation.previous (Z.of_int 2))) in
    if Z.leq target violation.previous then Status.fail Internal_error "adaptive bound did not increase";
    let p=violation.place in
    direct.(p)<-true;
    next.(p)<-Z.max next.(p) target)violations;
  let propagated=ref [] in
  List.iter(fun violation->
    check();
    let members=orbit violation.place in
    let source=List.fold_left(fun best p->
      if Z.gt next.(p) next.(best) then p else best)violation.place members in
    let target=next.(source) in
    List.iter(fun p->
      if Z.lt next.(p) target then begin
        next.(p)<-target;
        if not direct.(p) then propagated:=(p,source)::!propagated
      end)members
  )violations;
  next,List.rev !propagated
