let destination filename =
 match Sys.getenv_opt "MCC_RUN_DIR" with
 | Some directory when directory<>""->Some(Filename.concat directory filename)
 | _->None

let write_atomic path value =
 let temporary=path^".tmp" in
 Yojson.Safe.to_file temporary value;Unix.rename temporary path

let write filename value = Option.iter(fun path->write_atomic path value)(destination filename)

let append_jsonl filename value =
 Option.iter(fun path->
   try
     let output=open_out_gen [Open_creat;Open_append;Open_text] 0o600 path in
     Fun.protect ~finally:(fun()->close_out_noerr output) (fun()->
       output_string output (Yojson.Safe.to_string value);
       output_char output '\n';
       flush output)
   with Sys_error _ | Unix.Unix_error _ | Out_of_memory -> ())
   (destination filename)

let journal_failure status message =
 append_jsonl "ctl-deadline-journal.jsonl" (`Assoc[
   "event",`String "solver_failure";
   "status",`String status;
   "message",`String message;
   "wall_time_unix_seconds",`Float(Unix.gettimeofday())])

type answers = {
  path : string;
  input : (string * Yojson.Safe.t) list;
  mutable verdicts : (string * Yojson.Safe.t) list;
  mutable metrics : (string * Yojson.Safe.t) list;
}

let answers = ref None

let start_answers input =
  answers:=Option.map(fun path->{path;input;verdicts=[];metrics=[]})
    (destination "partial-result.json")

let verdict_observer=ref ignore

let with_verdict_observer observe run =
  let previous= !verdict_observer in
  verdict_observer:=observe;
  Fun.protect ~finally:(fun()->verdict_observer:=previous) run

let with_additional_verdict_observer observe run =
  let previous= !verdict_observer in
  with_verdict_observer (fun verdict->previous verdict;observe verdict) run

let without_answers run =
  let saved= !answers in
  answers:=None;
  Fun.protect ~finally:(fun()->answers:=saved) (fun()->with_verdict_observer ignore run)

let answer_snapshot () = match !answers with
 | Some a when a.verdicts<>[] || a.metrics<>[] ->
   a.input @ ["result",`Assoc(("verdicts",`Assoc a.verdicts)::a.metrics)]
 | _->[]

let update_answers update =
  Option.iter(fun a->if update a then
    try write_atomic a.path (`Assoc(answer_snapshot()))
    with Sys_error _ | Unix.Unix_error _ -> ()) !answers

let verdict (id,value) =
  if value<>`Null then begin
    !verdict_observer (id,value);
    update_answers(fun a->
    match List.assoc_opt id a.verdicts with
    | Some previous when previous=value->false
    | Some _->Status.fail Internal_error ("conflicting completed verdicts for "^id)
    | None->a.verdicts<-(id,value)::a.verdicts;true)
  end

let metric_transform=ref (fun _ value->value)

let with_metric_transform transform run =
  let previous= !metric_transform in
  metric_transform:=(fun key value->previous key (transform key value));
  Fun.protect ~finally:(fun()->metric_transform:=previous) run

let exact_metric key value =
  let value= !metric_transform key value in
  if value<>`Null then update_answers(fun a->
    match List.assoc_opt key a.metrics with
    | Some previous when previous=value->false
    | Some _->Status.fail Internal_error ("conflicting exact measures for "^key)
    | None->a.metrics<-(key,value)::a.metrics;true)

let complete_answers = function
 | `Assoc fields->
   (match List.assoc_opt "verdicts" fields with Some(`Assoc xs)->List.iter verdict xs | _->());
   List.iter(fun key->Option.iter (exact_metric key) (List.assoc_opt key fields))
     ["states";"transitions";"max_token_per_marking";"max_token_in_place";"deadlocks"]
 | _->()

let table_statistics caches memory =
  let fields counters=`Assoc(List.map(fun (key,value)->key,`Int value)counters) in
  ["table_stats",`Assoc["operations",`Assoc(List.map(fun (name,counters)->name,fields counters)caches);
    "memory",fields memory]]

let table_failure : (string * Yojson.Safe.t) list ref = ref []

let with_table_statistics snapshot run =
  match run () with
  | result -> result
  | exception ((Out_of_memory | Status.Error((Status.Out_of_memory | Status.Timeout),_)) as exn) ->
    let backtrace=Printexc.get_raw_backtrace () in
    (try table_failure:=snapshot () with Out_of_memory -> ());
    Printexc.raise_with_backtrace exn backtrace

let table_failure_fields () = !table_failure

(* Atomic checkpoints at phase changes and selected exploration rounds. A killed
   worker may leave diagnostics, but only its final result can establish SOLVED. *)
let create ?(filename="progress.json") ~started () =
 let destination=destination filename in
 fun ?(details=[]) phase step->match destination with
 | None->()
 | Some path->
   let stats=Gc.quick_stat() in
   let bytes words=Int64.mul(Int64.of_int words)(Int64.of_int(Sys.word_size/8)) in
   let runtime_memory=`Assoc["ocaml_heap_bytes",`Intlit(Int64.to_string(bytes stats.heap_words));
     "ocaml_live_bytes",`Intlit(Int64.to_string(bytes stats.live_words));
     "minor_collections",`Int stats.minor_collections;"major_collections",`Int stats.major_collections] in
   let value=`Assoc(["phase",`String phase;"step",(match step with None->`Null|Some name->`String name);
     "elapsed_seconds",`Float(max 0.(Unix.gettimeofday()-.started));"runtime_memory",runtime_memory] @ details) in
   write_atomic path value
