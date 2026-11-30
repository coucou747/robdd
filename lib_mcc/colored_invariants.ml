let aggregate (plan:Colored_slots.plan) =
  let places=Array.mapi(fun i (p:Colored_slots.place)->
      Petri_reduction.Net.{id=Colored_slots.place_id p;initial=Colored_slots.token_total plan Colored_slots.initial i})(Colored_slots.places plan) in
  let arcs=List.map(fun (a:Colored_slots.arc)->Colored_slots.arc_place a,Z.of_int (Colored_slots.arc_weight a)) in
  (* Every binding has the same effect on total tokens per place. Erasing
     colors and guards therefore preserves these conservation equations. *)
  let transitions=Array.map(fun (e:Colored_slots.event)->
      Petri_reduction.Net.transition (Colored_slots.event_id e) (arcs (Colored_slots.inputs e)) (arcs (Colored_slots.outputs e)))(Colored_slots.events plan) in
  Petri_reduction.Net.{places;transitions}

let application operator args = "("^operator^" "^String.concat " " args^")"
let number n =
  if Z.sign n<0 then application "-" [Z.to_string(Z.neg n)] else Z.to_string n
let place_name i = "p"^string_of_int i

let sum offset terms =
  let terms=List.map(fun (p,w)->application "*" [number w;place_name p])terms in
  match terms with
  | []->number offset
  | [term] when Z.equal offset Z.zero->term
  | _->application "+" (number offset::terms)

let boolean operator identity = function
  | []->string_of_bool identity
  | [term]->term
  | terms->application operator terms

let rec predicate ~check lookup positive formula =
  check();
  let children=List.map (predicate ~check lookup positive) in
  match formula with
  | Property.True->string_of_bool positive
  | Property.False->string_of_bool(not positive)
  | Property.Neg f->predicate ~check lookup (not positive) f
  | Property.And fs | Property.Or fs->
    let conjunctive=match formula with Property.And _->positive | _->not positive in
    if conjunctive then boolean "and" true (children fs) else boolean "or" false (children fs)
  | Property.Le(left,right)->
    (match Property.linear ~check lookup left right with
     | None->"true"
     | Some (offset,terms)->
       let difference=sum offset terms in
       (* Token expressions are integral. Negation requires at least one,
          even though the proof solver works over the rationals. *)
       if positive then application "<=" [difference;"0"] else application ">=" [difference;"1"])
  | _->"true"

let script ~check ~query_ms (plan:Colored_slots.plan) queries =
  let net=aggregate plan in
  let incidence=Petri_reduction.Incidence.make net in
  let invariants=Petri_reduction.Invariants.basis ~check incidence in
  let places=Colored_slots.index (Array.to_list(Array.map Colored_slots.place_id (Colored_slots.places plan))) in
  let buffer=Buffer.create 4096 in
  let line text=Buffer.add_string buffer text;Buffer.add_char buffer '\n' in
  let assert_ operator left right=line(application "assert" [application operator [left;right]]) in
  line "(set-logic QF_LRA)";
  line "(set-option :print-success false)";
  line (Printf.sprintf "(set-option :timeout %d)" query_ms);
  Array.iteri(fun p field->
      let name=place_name p in
      line ("(declare-const "^name^" Real)");
      assert_ ">=" name "0";
      if field>=0 then assert_ "<=" name (string_of_int (Colored_slots.anchor_size plan)))(Colored_slots.coordinates plan);
  Array.iter(fun weights->
      check();
      let initial=Array.fold_left Z.add Z.zero
          (Array.mapi(fun i (p:Petri_reduction.Net.place)->Z.mul weights.(i) p.initial)net.places) in
      assert_ "=" (sum Z.zero (Petri_reduction.Net.dense_arcs weights)) (number initial))invariants;
  line "(check-sat)";
  List.iter(fun (_,goal,_)->
      line "(push 1)";
      line (application "assert" [predicate ~check (Hashtbl.find places) true goal]);
      line "(check-sat)";
      line "(pop 1)")queries;
  Buffer.contents buffer

exception Proof_budget

let run ~check input =
  let source=Filename.temp_file "mcc-invariants" ".smt2" in
  Fun.protect ~finally:(fun()->Sys.remove source) (fun()->
      let output=Filename.temp_file "mcc-invariants" ".out" in
      Fun.protect ~finally:(fun()->Sys.remove output) (fun()->
          Out_channel.with_open_bin source (fun ch->output_string ch input);
          let with_fd path flags f =
            let fd=Unix.openfile path (Unix.O_CLOEXEC::flags) 0o600 in
            Fun.protect ~finally:(fun()->Unix.close fd) (fun()->f fd) in
          check();
          let pid=with_fd source [Unix.O_RDONLY] (fun stdin->
              with_fd output [Unix.O_WRONLY] (fun stdout->
                  with_fd "/dev/null" [Unix.O_WRONLY] (fun stderr->
                      Unix.create_process "python3" [|"python3";"scripts/mcc_z3.py"|] stdin stdout stderr))) in
          let rec wait flags =
            try Unix.waitpid flags pid with Unix.Unix_error(Unix.EINTR,_,_)->wait flags in
          let finished=ref false in
          let status=Fun.protect ~finally:(fun()->
              if not !finished then begin
                (try Unix.kill pid Sys.sigkill with Unix.Unix_error(Unix.ESRCH,_,_)->());
                ignore(wait [])
              end) (fun()->
                let rec poll () =
                  match wait [Unix.WNOHANG] with
                  | 0,_->check();Unix.sleepf 0.01;poll()
                  | _,status->finished:=true;status in
                poll()) in
          match status with
          | Unix.WEXITED 0->In_channel.with_open_text output In_channel.input_lines
              |> List.map String.trim |> List.filter ((<>)"")
          | _->[]))

let prove ~check ~timeout (plan:Colored_slots.plan) queries =
  let dimension=Array.length (Colored_slots.places plan) in
  if dimension=0 || dimension>256 || Array.length (Colored_slots.events plan)>100_000/dimension then []
  else
    let budget=min 5. (timeout *. 0.1) in
    let deadline=Unix.gettimeofday()+.budget in
    let proof_check () =
      check();
      if Unix.gettimeofday()>=deadline then raise Proof_budget in
    let query_ms=max 1 (min 200 (int_of_float(budget *. 500.))) in
    try
      let input=script ~check:proof_check ~query_ms plan queries in
      match run ~check:proof_check input with
      | "sat"::answers when List.length answers=List.length queries &&
          List.for_all(fun answer->List.mem answer ["sat";"unsat";"unknown"])answers->
        List.combine queries answers |> List.filter_map(fun ((id,_,answer),result)->
            if result="unsat" then Some(id,not answer) else None)
      | _->[]
    with Proof_budget | Unix.Unix_error _ | Sys_error _ -> []
