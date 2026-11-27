open Property

(* The finite graph uses the solver's deadlock convention. AX is vacuous;
   strong eventuality and until require a successor outside their goal. *)
let make ~check edges ~atom =
  let n=Array.length edges in
  let reverse=Array.make n [] in
  Array.iteri(fun source row->
      check();
      List.iter(fun(_,target)->reverse.(target)<-source::reverse.(target))row)edges;
  let negate=Array.map not in
  let combine op a b=Array.map2 op a b in
  let least ~universal allowed goal =
    let reached=Array.copy goal in
    let pending=Queue.create() in
    let remaining=if universal then Array.map List.length edges else [||] in
    Array.iteri(fun i yes->if yes then Queue.push i pending)goal;
    while not(Queue.is_empty pending) do
      check();
      let target=Queue.pop pending in
      List.iter(fun source->
          if not reached.(source) && allowed.(source) then begin
            if universal then remaining.(source)<-remaining.(source)-1;
            if not universal || remaining.(source)=0 then begin
              reached.(source)<-true;
              Queue.push source pending
            end
          end)reverse.(target)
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
        | Deadlock->Array.map ((=)[])edges
        | Fireable _ | Le _->Array.init n (fun i->check();atom i formula)
        | Neg f->negate(evaluate f)
        | And fs->List.fold_left(fun a f->combine (&&) a (evaluate f))all fs
        | Or fs->List.fold_left(fun a f->combine (||) a (evaluate f))empty fs
        | EX f->let target=evaluate f in Array.map(List.exists(fun(_,j)->target.(j)))edges
        | AX f->let target=evaluate f in Array.map(List.for_all(fun(_,j)->target.(j)))edges
        | EF f->least ~universal:false all (evaluate f)
        | AF f->least ~universal:true all (evaluate f)
        | EG f->negate(least ~universal:true all (negate(evaluate f)))
        | AG f->negate(least ~universal:false all (negate(evaluate f)))
        | EU(a,b)->least ~universal:false (evaluate a) (evaluate b)
        | AU(a,b)->least ~universal:true (evaluate a) (evaluate b) in
      Hashtbl.add cache formula result;
      result in
  evaluate
