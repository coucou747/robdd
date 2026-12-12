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

exception Probe_expired

(* The counts of actual firings satisfy the relaxed state equation. An
   unsatisfiable goal is therefore unreachable in the original network. *)
let excluded ?(sparse=false) ~check ~timeout (net:Petri_reduction.Net.t) goals =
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
    let buffer=Buffer.create 4096 in
    let line text=Buffer.add_string buffer text;Buffer.add_char buffer '\n' in
    let declare name =
      line ("(declare-const "^name^" Real)");
      line (application "assert" [application ">=" [name;"0"]]) in
    let firing_name i="f"^string_of_int i in
    let effects=Array.make places [] in
    line "(set-logic QF_LRA)";
    line "(set-option :print-success false)";
    line (if sparse then "(set-option :timeout 350)" else "(set-option :timeout 100)");
    Array.iteri(fun event (tr:Petri_reduction.Net.transition)->
      check_probe();
      let name=firing_name event in
      declare name;
      List.iter(fun (place,delta)->
        effects.(place)<-application "*" [number delta;name]::effects.(place))tr.delta
    )net.transitions;
    Array.iteri(fun place (record:Petri_reduction.Net.place)->
      check_probe();
      let name=place_name place in
      declare name;
      let initial=number record.initial in
      let value=match effects.(place) with
        | []-> initial
        | changes->application "+" (initial::changes) in
      line(application "assert" [application "=" [name;value]]))net.places;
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
