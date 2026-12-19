let application operator args = "("^operator^" "^String.concat " " args^")"
let number n =
  if Z.sign n<0 then application "-" [Z.to_string(Z.neg n)] else Z.to_string n
let place_name i = "p"^string_of_int i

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
                      Unix.create_process "python3" [|"python3";(Script_path.resolve "mcc_z3.py")|] stdin stdout stderr))) in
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

exception Probe_expired

let firing_name i = "f"^string_of_int i

let equations ~check ~logic ~sort ~timeout_ms (net:Petri_reduction.Net.t) =
  let places=Array.length net.places in
    let buffer=Buffer.create 4096 in
    let line text=Buffer.add_string buffer text;Buffer.add_char buffer '\n' in
    let declare name =
      line ("(declare-const "^name^" "^sort^")");
      line (application "assert" [application ">=" [name;"0"]]) in
    let effects=Array.make places [] in
    line ("(set-logic "^logic^")");
    line "(set-option :print-success false)";
    line (Printf.sprintf "(set-option :timeout %d)" timeout_ms);
    Array.iteri(fun event (tr:Petri_reduction.Net.transition)->
      check();
      let name=firing_name event in
      declare name;
      List.iter(fun (place,delta)->
        effects.(place)<-application "*" [number delta;name]::effects.(place))tr.delta
    )net.transitions;
    Array.iteri(fun place (record:Petri_reduction.Net.place)->
      check();
      let name=place_name place in
      declare name;
      let initial=number record.initial in
      let value=match effects.(place) with
        | []-> initial
        | changes->application "+" (initial::changes) in
      line(application "assert" [application "=" [name;value]]))net.places;
  buffer,line

(* The counts of actual firings satisfy the relaxed state equation. An
   unsatisfiable goal is therefore unreachable in the original network. *)
let excluded ?(sparse=false) ~check ~timeout (net:Petri_reduction.Net.t) goals =
  (* The state equation sees effects only. A single column stands for the
     sum of the firing counts of all transitions with that effect. *)
  let net=if sparse && Array.length net.transitions>24_000 then begin
    let seen=Hashtbl.create 1024 in
    let transitions=Array.to_list net.transitions |> List.filter(fun tr->
      check();
      let delta=tr.Petri_reduction.Net.delta in
      if delta=[] || Hashtbl.mem seen delta then false
      else (Hashtbl.add seen delta ();true)) |> Array.of_list in
    {net with transitions}
  end else net in
  let places=Array.length net.places and events=Array.length net.transitions in
  let exceeds_budget =
    if sparse then
      places>12_000 || events>24_000 ||
      Array.fold_left(fun n (tr:Petri_reduction.Net.transition)->n+List.length tr.delta)0 net.transitions>120_000
    else places>384 || (places>0 && events>100_000/places) in
  if goals=[] || places=0 || exceeds_budget then [] else
  let deadline=Unix.gettimeofday()+.timeout in
  let check_probe () =
    check();
    if Unix.gettimeofday()>=deadline then raise Probe_expired in
  try
    let buffer,line=equations ~check:check_probe ~logic:"QF_LRA" ~sort:"Real"
      ~timeout_ms:(if sparse then 350 else 100) net in
    line "(check-sat)";
    List.iter(fun (_,goal)->
      check_probe();
      line "(push 1)";
      line(application "assert" [goal]);
      line "(check-sat)";
      line "(pop 1)")goals;
    match run ~check:check_probe (Buffer.contents buffer) with
    | "sat"::answers when List.length answers=List.length goals ->
      List.filter_map(fun ((key,_),result)->if result="unsat" then Some key else None)
        (List.combine goals answers)
    | _->[]
  with Probe_expired | Unix.Unix_error _ | Sys_error _ -> []


let read_values lines =
  let tokens=String.concat " " lines
    |> String.map(fun c->if c='(' || c=')' || c='\t' then ' ' else c)
    |> String.split_on_char ' ' |> List.filter ((<>)"") in
  let values=Hashtbl.create 32 in
  let rec read = function
    | name::value::rest->
      let value=Z.of_string value in
      if Z.sign value<0 || Hashtbl.mem values name then raise Probe_expired;
      Hashtbl.add values name value;read rest
    | []->values
    | _->raise Probe_expired in
  read tokens

(* Propose a short nonempty multiset with zero net effect. It must still be
   ordered and replayed before it can serve as a cycle witness. *)
let balanced_firings ~check ~limit ~groups ~blocked (net:Petri_reduction.Net.t) =
  let count=Array.length net.transitions in
  if count=0 || List.exists ((=) []) groups then None else
  try
    let b,line=equations ~check ~logic:"QF_LIA" ~sort:"Int" ~timeout_ms:750 net in
    let names=List.init count firing_name in
    let sum=function [name]->name | names->application "+" names in
    let assert_ f=line(application "assert" [f]) in
    let total=sum names in
    assert_(application ">=" [total;"1"]);
    assert_(application "<=" [total;string_of_int limit]);
    Array.iteri(fun p (place:Petri_reduction.Net.place)->
      check();assert_(application "=" [place_name p;number place.initial]))net.places;
    let producers=Array.make (Array.length net.places) [] in
    Array.iteri(fun i (tr:Petri_reduction.Net.transition)->
      List.iter(fun (p,d)->if Z.sign d>0 then producers.(p)<-firing_name i::producers.(p))tr.delta)
      net.transitions;
    Array.iteri(fun i (tr:Petri_reduction.Net.transition)->
      check();
      List.iter(fun (p,w)->if Z.lt net.places.(p).initial w then
        let absent=application "=" [firing_name i;"0"] in
        match producers.(p) with
        | []->assert_ absent
        | sources->assert_(application "or" [absent;application ">" [sum sources;"0"]]))tr.pre)
      net.transitions;
    List.iter(fun group->
      assert_(application ">" [sum(List.map firing_name group);"0"]))groups;
    List.iter(fun counts->
      let same=List.mapi(fun i n->application "=" [firing_name i;string_of_int n])counts in
      assert_(application "not" [application "and" same]))blocked;
    line "(check-sat)";
    line(application "get-value" [application (List.hd names) (List.tl names)]);
    match run ~check (Buffer.contents b) with
    | "sat"::lines->
      let values=read_values lines in
      Some(List.map(fun name->Z.to_int(Hashtbl.find values name))names)
    | _->None
  with Probe_expired | Not_found | Invalid_argument _ | Z.Overflow | Unix.Unix_error _ | Sys_error _ -> None

type threshold_result = Excluded | Candidate of Z.t array | Unknown

let deadlock_candidate ~check ~deadline ?max_firings ?(blocked=[])
    (net:Petri_reduction.Net.t) ~bounds ~certified ~sums =
  let count=Array.length net.transitions in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Probe_expired in
  let sum = function []->"0" | [one]->one | terms->application "+" terms in
  try
    check();
    let b,line=equations ~check ~logic:"QF_LIA" ~sort:"Int" ~timeout_ms:5000 net in
    let assert_ f=line(application "assert" [f]) in
    Array.iteri(fun p bound->
      check();
      if certified.(p) then assert_(application "<=" [place_name p;number bound]))bounds;
    List.iter(fun (law:Marking_facts.sum)->
      check();
      let total=sum(List.map(fun (p,w)->application "*" [number w;place_name p])law.terms) in
      assert_(application (if law.exact then "=" else "<=") [total;number law.limit]))sums;
    Array.iter(fun (tr:Petri_reduction.Net.transition)->
      check();
      let disabled=List.map(fun (p,w)->application "<" [place_name p;number w])tr.pre in
      assert_(match disabled with
        | []->"false" | [one]->one | clauses->application "or" clauses))net.transitions;
    let names=List.init count firing_name in
    Option.iter(fun limit->
      assert_(application "<=" [sum names;number limit]))max_firings;
    List.iter(fun counts->
      let same=Array.to_list(Array.mapi(fun i n->
        application "=" [firing_name i;number n])counts) in
      assert_(application "not" [application "and" same]))blocked;
    line "(check-sat)";
    match run ~check (Buffer.contents b) with
    | ["unsat"]->Excluded
    | ["sat"] when count=0->Candidate [||]
    | ["sat"]->
      line(application "get-value" [application (List.hd names) (List.tl names)]);
      (match run ~check (Buffer.contents b) with
       | "sat"::lines->
         let values=read_values lines in
         Candidate(Array.init count(fun i->Hashtbl.find values (firing_name i)))
       | _->Unknown)
    | _->Unknown
  with Probe_expired | Not_found | Invalid_argument _ | Unix.Unix_error _ | Sys_error _ -> Unknown

let threshold_marking ~per_place ~check ~deadline (net:Petri_reduction.Net.t) places threshold =
  let count=Array.length net.transitions in
  if places=[] || Array.length net.places>12_000 || count>24_000 ||
     Array.fold_left(fun n (tr:Petri_reduction.Net.transition)->n+List.length tr.delta)0 net.transitions>120_000
  then Unknown else
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Probe_expired in
  let names=List.map place_name places in
  let combine op = function [one]->one | values->application op values in
  let at_least terms=application ">=" [terms;number threshold] in
  let goal=if per_place then combine "or" (List.map at_least names)
    else at_least(combine "+" names) in
  try
    let b,line=equations ~check ~logic:"QF_LIA" ~sort:"Int" ~timeout_ms:1500 net in
    line(application "assert" [goal]);
    line "(check-sat)";
    let sat=Buffer.contents b in
    match run ~check sat with
    | ["unsat"]->Excluded
    | ["sat"] when count>0->
      line(application "get-value" [application (firing_name 0) (List.init (count-1)(fun i->firing_name(i+1)))]);
      (match run ~check (Buffer.contents b) with
       | "sat"::lines->
         let values=read_values lines in
         Candidate(Array.init count(fun i->Hashtbl.find values (firing_name i)))
       | _->Unknown)
    | _->Unknown
  with Probe_expired | Not_found | Invalid_argument _ | Unix.Unix_error _ | Sys_error _ -> Unknown

(* A candidate firing vector is advisory. The separate exclusion query
   certifies the upper bound even when optimization is interrupted. *)
let maximize_marking ?(per_place=false) ~check ~deadline (net:Petri_reduction.Net.t) places =
  if Array.length net.places>384 || Array.length net.transitions>1024 || places=[] then None else
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Probe_expired in
  try
    check();
    let buffer,line=equations ~check ~logic:"QF_LIA" ~sort:"Int" ~timeout_ms:750 net in
    let baseline=Buffer.contents buffer in
    let place_names=List.map place_name places in
    let objective=match place_names with
      | [name]->name | names->application "+" names in
    let comparison op value =
      if per_place then
        let clauses=List.map(fun p->application op [p;value])place_names in
        match clauses with [clause]->clause | _->application "or" clauses
      else application op [objective;value] in
    let count=Array.length net.transitions in
    let names=List.init count firing_name in
    line "(declare-const maximum Int)";
    line(application "assert" [comparison "=" "maximum"]);
    line "(maximize maximum)";
    line "(check-sat)";
    line(application "get-value" [application "maximum" names]);
    match run ~check (Buffer.contents buffer) with
    | "sat"::lines->
      let values=read_values lines in
      let cap=Hashtbl.find values "maximum" in
      let firings=Array.init count(fun i->Hashtbl.find values (firing_name i)) in
      let above=application "assert" [comparison ">" (number cap)] in
      if run ~check (baseline^above^"\n(check-sat)\n")=["unsat"] then Some(cap,firings)
      else None
    | _->None
  with Probe_expired | Not_found | Invalid_argument _ | Unix.Unix_error _ | Sys_error _ -> None

let exclude_with_invariants ~check ~timeout ~bounds ~certified ~sums ?(weighted_sums=[]) goals =
  if goals=[] || timeout<=0. then [] else
  let deadline=Unix.gettimeofday()+.timeout in
  let check ()=check();if Unix.gettimeofday()>=deadline then raise Probe_expired in
  let excluded=ref [] in
  try
    List.iter(fun (key,support,goal)->
      check();
      let selected=Hashtbl.create (List.length support) in
      List.iter(fun p->Hashtbl.replace selected p ())support;
      let b=Buffer.create 2048 in
      let line text=Buffer.add_string b text;Buffer.add_char b '\n' in
      let assert_ f=line(application "assert" [f]) in
      line "(set-logic QF_LRA)";
      line "(set-option :timeout 350)";
      List.iter(fun p->
        check();
        let name=place_name p in
        line("(declare-const "^name^" Real)");
        assert_(application ">=" [name;"0"]);
        if certified.(p) then assert_(application "<=" [name;number bounds.(p)]))support;
      List.iter(fun (places,cap)->
        check();
        let terms=Array.to_list places |> List.filter_map(fun p->
          if Hashtbl.mem selected p then Some(place_name p) else None) in
        match terms with
        | _::_::_->assert_(application "<=" [application "+" terms;number cap])
        | _->())sums;
      List.iter(fun (terms,cap,exact)->
        check();
        let visible=List.filter(fun (p,_)->Hashtbl.mem selected p)terms in
        let weighted=List.map(fun (p,w)->application "*" [number w;place_name p])visible in
        match weighted with
        | []->()
        | _->
          let sum=match weighted with [term]->term | _->application "+" weighted in
          let operator=if exact && List.length visible=List.length terms then "=" else "<=" in
          assert_(application operator [sum;number cap])
      )weighted_sums;
      assert_ goal;
      line "(check-sat)";
      if run ~check (Buffer.contents b)=["unsat"] then excluded:=key::!excluded)goals;
    List.rev !excluded
  with Probe_expired | Unix.Unix_error _ | Sys_error _ -> List.rev !excluded
