open Property

(* The finite graph uses the solver's deadlock convention. AX is vacuous;
   strong eventuality and until require a successor outside their goal. *)
let make_csr ~check offsets targets ~atom =
  let n=Array.length offsets-1 in
  let m=Array.length targets in
  let reverse_offsets=Array.make (n+1) 0 in
  for edge=0 to m-1 do
    if edge land 65535=0 then check();
    reverse_offsets.(targets.(edge)+1)<-reverse_offsets.(targets.(edge)+1)+1
  done;
  for state=0 to n-1 do
    reverse_offsets.(state+1)<-reverse_offsets.(state+1)+reverse_offsets.(state)
  done;
  let reverse_sources=Array.make m 0 and cursor=Array.copy reverse_offsets in
  for source=0 to n-1 do
    if source land 65535=0 then check();
    for edge=offsets.(source) to offsets.(source+1)-1 do
      let target=targets.(edge) in
      let index=cursor.(target) in
      reverse_sources.(index)<-source;
      cursor.(target)<-index+1
    done
  done;
  let negate=Array.map not in
  let combine op a b=Array.map2 op a b in
  let least ~universal allowed goal =
    let reached=Array.copy goal in
    let pending=Queue.create() in
    let remaining=if universal then Array.init n (fun i->offsets.(i+1)-offsets.(i)) else [||] in
    Array.iteri(fun i yes->if yes then Queue.push i pending)goal;
    while not(Queue.is_empty pending) do
      check();
      let target=Queue.pop pending in
      for edge=reverse_offsets.(target) to reverse_offsets.(target+1)-1 do
        let source=reverse_sources.(edge) in
          if not reached.(source) && allowed.(source) then begin
            if universal then remaining.(source)<-remaining.(source)-1;
            if not universal || remaining.(source)=0 then begin
              reached.(source)<-true;
              Queue.push source pending
            end
          end
      done
    done;
    reached in
  let all=Array.make n true and empty=Array.make n false in
  let cache=Hashtbl.create 32 in
  let rec evaluate formula =
    check();
    match Hashtbl.find_opt cache formula with
    | Some result->result
    | None->
      let result=match formula with
        | True->all | False->empty
        | Deadlock->Array.init n (fun i->offsets.(i)=offsets.(i+1))
        | Fireable _ | Le _->Array.init n (fun i->check();atom i formula)
        | Neg f->negate(evaluate f)
        | And fs->List.fold_left(fun a f->combine (&&) a (evaluate f))all fs
        | Or fs->List.fold_left(fun a f->combine (||) a (evaluate f))empty fs
        | EX f->
          let target=evaluate f in
          Array.init n (fun i->
            let found=ref false and edge=ref offsets.(i) in
            while not !found && !edge<offsets.(i+1) do
              found:=target.(targets.(!edge));incr edge
            done;!found)
        | AX f->
          let target=evaluate f in
          Array.init n (fun i->
            let valid=ref true and edge=ref offsets.(i) in
            while !valid && !edge<offsets.(i+1) do
              valid:=target.(targets.(!edge));incr edge
            done;!valid)
        | EF f->least ~universal:false all (evaluate f)
        | AF f->least ~universal:true all (evaluate f)
        | EG f->negate(least ~universal:true all (negate(evaluate f)))
        | AG f->negate(least ~universal:false all (negate(evaluate f)))
        | EU(a,b)->least ~universal:false (evaluate a) (evaluate b)
        | AU(a,b)->least ~universal:true (evaluate a) (evaluate b) in
      Hashtbl.add cache formula result;
      result in
  evaluate

let make ~check edges ~atom =
  let n=Array.length edges in
  let offsets=Array.make (n+1) 0 in
  Array.iteri(fun i row->offsets.(i+1)<-offsets.(i)+List.length row)edges;
  let labels=Array.make offsets.(n) 0 and targets=Array.make offsets.(n) 0 in
  Array.iteri(fun state row->
      let edge=ref offsets.(state) in
      List.iter(fun(label,target)->labels.(!edge)<-label;targets.(!edge)<-target;incr edge)row)edges;
  make_csr ~check offsets targets ~atom

(* A frontier can omit successors. Compute lower and upper truth sets
   independently and report a verdict only when the two agree. *)
let make_prefix ~check ~successors ~complete ~atom =
  let n=Array.length successors in
  let all=Array.make n true and none=Array.make n false in
  let negate (lower,upper)=Array.map not upper,Array.map not lower in
  let step ~universal ~strong ~upper set =
    Array.mapi(fun i edges->
      check();
      if universal then
        let progress=edges<>[] || (upper && not complete.(i)) in
        (not strong || progress) && (complete.(i) || upper) &&
          List.for_all (Array.get set) edges
      else (upper && not complete.(i)) || List.exists (Array.get set) edges)successors in
  let least ~universal allowed goal =
    let close upper allowed goal =
      let rec loop set =
        check();
        let pre=step ~universal ~strong:true ~upper set in
        let next=Array.mapi(fun i value->value || (allowed.(i) && pre.(i)))goal in
        if next=set then next else loop next in
      loop goal in
    close false (fst allowed) (fst goal),close true (snd allowed) (snd goal) in
  let boolean op (al,au) (bl,bu)=Array.map2 op al bl,Array.map2 op au bu in
  let memo=Hashtbl.create 32 in
  let rec evaluate formula =
    check();
    match Hashtbl.find_opt memo formula with
    | Some value->value
    | None->
      let value=match formula with
        | True->all,all | False->none,none
        | Fireable _ | Le _ | Deadlock->
          let values=Array.init n (fun i->check();atom i formula) in
          Array.map ((=) (Some true))values,Array.map ((<>) (Some false))values
        | Neg f->negate(evaluate f)
        | And fs->List.fold_left(fun a f->boolean (&&) a (evaluate f))(all,all)fs
        | Or fs->List.fold_left(fun a f->boolean (||) a (evaluate f))(none,none)fs
        | EX f | AX f->
          let universal=match formula with AX _->true | _->false in
          let lower,upper=evaluate f in
          step ~universal ~strong:false ~upper:false lower,step ~universal ~strong:false ~upper:true upper
        | EF f->least ~universal:false (all,all) (evaluate f)
        | AF f->least ~universal:true (all,all) (evaluate f)
        | EG f->negate(least ~universal:true (all,all) (negate(evaluate f)))
        | AG f->negate(least ~universal:false (all,all) (negate(evaluate f)))
        | EU(a,b)->least ~universal:false (evaluate a) (evaluate b)
        | AU(a,b)->least ~universal:true (evaluate a) (evaluate b) in
      Hashtbl.add memo formula value;value in
  fun formula->
    let lower,upper=evaluate formula in
    if lower.(0) then Some true else if not upper.(0) then Some false else None
