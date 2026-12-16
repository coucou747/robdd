(* An exact product of independent reachable sets. Each component exports
   tuples, so two sums that read the same component stay correlated. *)
let decide ~check ~deadline ~place ~owner ~summarize target =
  let open State_equation in
  let exception Incomplete in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Incomplete in
  let components=Hashtbl.create 8 and atoms=Hashtbl.create 16 in
  let name component atom=Printf.sprintf "s%d_%d" component atom in
  let rec encode formula =
    check();
    match formula with
    | Property.True->"true"
    | Property.False->"false"
    | Property.Neg f->application "not" [encode f]
    | Property.And fs->boolean "and" "true" fs
    | Property.Or fs->boolean "or" "false" fs
    | Property.Le(a,b)->
      (match Hashtbl.find_opt atoms formula with
       | Some label->label
       | None->
         let id=Hashtbl.length atoms in
         if id>=32 then raise Incomplete;
         let offset,terms=match Property.linear ~check place a b with
           | Some result->result | None->raise Incomplete in
         let parts=Hashtbl.create 4 in
         List.iter(fun (p,w)->
           let k=owner p in
           let old=Option.value ~default:[] (Hashtbl.find_opt parts k) in
           Hashtbl.replace parts k ((p,w)::old))terms;
         let names=Hashtbl.fold(fun k terms names->
           let old=Option.value ~default:[] (Hashtbl.find_opt components k) in
           Hashtbl.replace components k ((id,terms)::old);
           name k id::names)parts [] |> List.sort String.compare in
         let sum=match names with []->number offset | _->application "+" (number offset::names) in
         let label=application "<=" [sum;"0"] in
         Hashtbl.add atoms formula label;label)
    | _->raise Incomplete
  and boolean op neutral fs=match fs with []->neutral | [f]->encode f | _->application op (List.map encode fs) in
  try
    let goal=encode target in
    if Hashtbl.length components<2 then None else
    let script=Buffer.create 2048 in
    let line s=
      check();
      if Buffer.length script+String.length s>1_048_576 then raise Incomplete;
      Buffer.add_string script s;Buffer.add_char script '\n' in
    let assert_ f=line(application "assert" [f]) in
    line "(set-logic QF_LIA)";
    line "(set-option :timeout 500)";
    let combine operator= function [one]->one | values->application operator values in
    Hashtbl.to_seq components |> List.of_seq |> List.sort compare |> List.iter(fun (component,atoms)->
      let variables=Array.of_list(List.map(fun(id,_)->name component id)atoms) in
      let terms=Array.of_list(List.map snd atoms) in
      let tuples=match summarize ~check component terms with
        | Some (_::_ as values)->values | _->raise Incomplete in
      Array.iter(fun v->line("(declare-const "^v^" Int)"))variables;
      assert_(combine "or" (List.map(fun tuple->
        check();
        Array.to_list(Array.map2(fun variable value->application "=" [variable;number value])variables tuple)
        |> combine "and")tuples)));
    assert_ goal;
    line "(check-sat)";
    match run ~check (Buffer.contents script) with
    | ["sat"]->Some true | ["unsat"]->Some false | _->None
  with Incomplete | Unix.Unix_error _ | Sys_error _ -> None

let tuples ~check ~terms ~tokens ~initial ~successors =
  let seen=Hashtbl.create 64 and values=Hashtbl.create 16 and pending=Queue.create () in
  let exception Too_large in
  let add marking =
    check();
    if not(Hashtbl.mem seen marking) then begin
      if Hashtbl.length seen>=2048 then raise Too_large;
      Hashtbl.add seen marking ();
      Queue.add marking pending;
      let tuple=Array.map(List.fold_left(fun n (p,w)->Z.add n (Z.mul w (tokens marking p))) Z.zero)terms in
      Hashtbl.replace values tuple ();
      if Hashtbl.length values>256 then raise Too_large
    end in
  try
    add initial;
    while not(Queue.is_empty pending) do
      check();successors (Queue.take pending) add
    done;
    Some(Hashtbl.to_seq_keys values |> List.of_seq |> List.sort compare)
  with Too_large->None
