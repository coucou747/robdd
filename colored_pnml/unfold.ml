open Model
module String_set = Set.Make(String)

exception Output_limit of int

let escape s =
  let b=Buffer.create (String.length s) in
  String.iter(fun c->Buffer.add_string b (match c with
    | '&'->"&amp;" | '<'->"&lt;" | '>'->"&gt;" | '"'->"&quot;" | '\''->"&apos;"
    | '\n'->"&#10;" | '\r'->"&#13;" | '\t'->"&#9;"
    | c->String.make 1 c))s;
  Buffer.contents b

let place_id p rank=Printf.sprintf "p%d_%d" p rank
let transition_id event binding=Printf.sprintf "t%d_%d" event binding

let static_markings ?(empty=Int_set.empty) ?(disabled=fun _->false) ~check model =
  let places=Array.length model.places in
  let writers=Array.make places 0 and consumers=Array.make places [] in
  let total p arcs =
    List.fold_left(fun total arc->
      if arc.place<>p then total else
      Option.bind total(fun n->Option.map (Z.add n) (fixed_count arc.inscription))
    )(Some Z.zero)arcs in
  let dead=Array.map(fun (event:event)->disabled event.id)model.events in
  let effects=Array.mapi(fun i event->
    check();
    if dead.(i) then [] else begin
    let touched=List.fold_left(fun seen arc->Int_set.add arc.place seen)Int_set.empty
      (event.inputs@event.outputs) in
    let places=Int_set.elements touched |> List.filter(fun p->
      not(preserves_marking p event) &&
      not(Int_map.is_empty model.places.(p).initial &&
        match total p event.inputs,total p event.outputs with
        | Some before,Some after->Z.leq after before
        | _->false)) in
    List.iter(fun p->writers.(p)<-writers.(p)+1)places;
    let minima=List.fold_left(fun totals arc->
      let n=Option.value ~default:Z.zero (fixed_count arc.inscription) in
      Int_map.update arc.place (fun previous->
        Some(Z.add n (Option.value ~default:Z.zero previous)))totals
    )Int_map.empty event.inputs in
    Int_map.iter(fun p n->if Z.sign n>0 then consumers.(p)<-(i,n)::consumers.(p))minima;
    List.iter(fun arc->
      if Int_set.mem arc.place empty then
        Option.iter(fun n->if Z.sign n>0 then
          consumers.(arc.place)<-(i,n)::consumers.(arc.place))(fixed_count arc.inscription)
    )event.outputs;
    places end)model.events in
  let queue=Queue.create () in
  Array.iteri(fun p count->if count=0 || Int_set.mem p empty then Queue.add p queue)writers;
  while not(Queue.is_empty queue) do
    check();
    let p=Queue.take queue in
    let initial=Int_map.fold(fun _ n total->Z.add total n)model.places.(p).initial Z.zero in
    List.iter(fun (event,minimum)->
      if not dead.(event) && Z.gt minimum initial then begin
        dead.(event)<-true;
        List.iter(fun q->
          writers.(q)<-writers.(q)-1;
          if writers.(q)=0 && not(Int_set.mem q empty) then Queue.add q queue)effects.(event)
      end)consumers.(p)
  done;
  Array.mapi(fun p count->count=0 || Int_set.mem p empty)writers,dead

let write ?(workers=1) ?(factor_reads=false) ?(empty_places=[]) ?(dead_events=[]) ~check ~max_bytes model channel =
  let plan=Parametric.unfold ~check ~factor_reads model in
  let model=plan.model in
  let emitted=Array.make (Array.length model.events) 0 in
  (* Reuse the initial multiset of fixed places to rule out bindings.
     Removing an impossible event can expose further fixed places. *)
  let names=List.fold_left(fun names id->String_set.add id names)String_set.empty empty_places in
  let empty=Array.fold_left(fun (p,empty) (place:place)->
    if String_set.mem place.id names then begin
      if not(Int_map.is_empty place.initial) then unsupported "certified empty colored place is initially marked";
      p+1,Int_set.add p empty
    end else p+1,empty) (0,Int_set.empty)model.places |> snd in
  let disabled=List.fold_left(fun names id->String_set.add id names)String_set.empty dead_events in
  let static,dead=static_markings ~empty ~disabled:(fun id->String_set.mem id disabled) ~check model in
  let initial=Simulation.initial model and plans=Simulation.prepare ~check model in
  let counts=Array.mapi(fun p bag->if static.(p) then Int_map.cardinal bag else 0)initial.bags in
  let written=ref 0 in
  let output ch text =
    let length=String.length text in
    if length>max_bytes - !written then raise(Output_limit(!written+length));
    output_string ch text;
    written:= !written+length in
  let emit text=output channel text in
  let fmt format=Printf.ksprintf emit format in
  let spool=Filename.temp_file ?temp_dir:(Sys.getenv_opt "MCC_IMPORT_TMP") "colored-mapping" ".xml" in
  Fun.protect ~finally:(fun()->Sys.remove spool) (fun()->
      emit "<?xml version=\"1.0\"?>\n<pnml xmlns=\"http://www.pnml.org/version-2009/grammar/pnml\">\n";
      emit "<net id=\"unfolded\" type=\"http://www.pnml.org/version-2009/grammar/ptnet\"><page id=\"page\">\n";
      let each_rank p (place:place) f =
        if static.(p) then Int_map.iter (fun rank _->check();f rank) place.initial
        else for rank=0 to place.sort.size-1 do check();f rank done in
      let each_place f=Array.iteri(fun p place->each_rank p place (f p place))model.places in
      each_place(fun p place rank->
          let id=place_id p rank in
          match Int_map.find_opt rank place.initial with
          | None->fmt "<place id=\"%s\"/>\n" id
          | Some n->fmt "<place id=\"%s\"><initialMarking><text>%s</text></initialMarking></place>\n" id (Z.to_string n));
      let plans=Array.map(fun (plan:Simulation.event_plan)->
        let required=List.filter(fun (p,_,_)->static.(p))plan.required
          |> List.stable_sort(fun (p,_,_) (q,_,_)->Int.compare counts.(p) counts.(q)) in
        {plan with required})plans in
      let firings ?range ~check index emit =
        let plan=plans.(index) in
        if not dead.(index) then Simulation.each_binding ?range ~check model plan initial (fun env->
          let pre=Bindings.bags ~check env plan.event.inputs in
          let static_pre=Int_map.filter(fun p _->static.(p))pre in
          if Simulation.enabled initial static_pre then begin
            let post=Bindings.bags ~check env plan.event.outputs in
            if Int_set.is_empty empty ||
               not(Int_map.exists(fun p bag->Int_set.mem p empty && not(Int_map.is_empty bag))post)
            then emit pre post
          end) in
      let emit_event index emit map run =
        let next_arc=ref 0 in
        let arc from into weight =
          incr next_arc;
          let inscription=if Z.equal weight Z.one then "" else
            "<inscription><text>"^Z.to_string weight^"</text></inscription>" in
          Printf.ksprintf emit "<arc id=\"a%d_%d\" source=\"%s\" target=\"%s\">%s</arc>\n"
            index !next_arc from into inscription in
        Printf.ksprintf map "<transition id=\"%s\">\n" (escape model.events.(index).id);
        let binding=ref 0 in
        run (fun pre post->
          let id=transition_id index !binding in
          incr binding;
          Printf.ksprintf emit "<transition id=\"%s\"/>\n" id;
          Printf.ksprintf map "<name>%s</name>\n" id;
          Int_map.iter(fun p->Int_map.iter(fun rank w->arc (place_id p rank) id w))pre;
          Int_map.iter(fun p->Int_map.iter(fun rank w->arc id (place_id p rank) w))post);
        emitted.(index)<- !binding;
        map "</transition>\n" in
      Out_channel.with_open_bin spool (fun mapping->
        let size=Array.length model.events in
        let lanes=Mcc_domains.count ~workers ~jobs:workers in
        let sequential index=emit_event index emit (output mapping) (firings ~check index) in
        if lanes=1 || size=0 then
          for index=0 to size-1 do sequential index done
        else begin
          let paths=ref [] in
          let fragment () =
            let path=Filename.temp_file ?temp_dir:(Sys.getenv_opt "MCC_IMPORT_TMP") "colored-event" ".part" in
            paths:=path::!paths;
            path in
          Fun.protect ~finally:(fun()->List.iter Sys.remove !paths) (fun()->
            let fragments=Array.init lanes (fun _->let body=fragment () in body,fragment ()) in
            let buffer=Bytes.create 65536 in
            let append path channel =
              In_channel.with_open_bin path (fun source->
                let rec copy () =
                  check();
                  let n=input source buffer 0 (Bytes.length buffer) in
                  if n>0 then begin output channel (Bytes.sub_string buffer 0 n);copy () end in
                copy ()) in
            let run_fragments jobs build consume =
              (* Fragments and their copies coexist during the merge. Leave
                 room for both and revert to streaming if a batch is large. *)
              let allowance=min (512*1024*1024) ((max_bytes- !written)/2) in
              let reserved=Atomic.make 0 in
              let full=Atomic.make false in
              let exception Fragment_limit in
              let check_fragment ()=check();if Atomic.get full then raise Fragment_limit in
              let write channel text =
                let length=String.length text in
                let previous=Atomic.fetch_and_add reserved length in
                if length>allowance-previous then begin
                  Atomic.set full true;
                  raise Fragment_limit
                end;
                output_string channel text in
              let prepared=try
                Mcc_domains.iter ~workers:lanes jobs (fun i->build ~check:check_fragment ~write i);
                true
              with Fragment_limit->false in
              if prepared then consume ();
              for i=0 to jobs-1 do
                let body,map=fragments.(i) in
                Out_channel.with_open_bin body ignore;
                Out_channel.with_open_bin map ignore
              done;
              prepared in
            let split first last =
              let width=last-first in
              let base,extra=width/lanes,width mod lanes in
              Array.init lanes (fun i->
                let start=first+i*base+min i extra in
                start,start+base+Bool.to_int(i<extra)) in
            let ranges=Array.mapi(fun index plan->
              if dead.(index) then None else
              let first,last=Simulation.binding_range ~check model plan initial in
              (* Split wide outer loops. Narrow events are still batched by
                 event so generating a few bindings never needs its own wave. *)
              if last-first>=64 then Some(split first last) else None)plans in
            let split_event index ranges =
              let prepared=run_fragments (Array.length ranges)
                (fun ~check ~write i->
                  let body,_=fragments.(i) in
                  Out_channel.with_open_bin body (fun out->
                    firings ~range:ranges.(i) ~check index (fun pre post->
                      write out (Marshal.to_string (pre,post) []))))
                (fun()->emit_event index emit (output mapping) (fun add->
                  (* Only private fragments written above are decoded. Assign
                     binding and arc IDs here, in the original visit order. *)
                  Array.iteri(fun i _->
                    let body,_=fragments.(i) in
                    In_channel.with_open_bin body (fun input->
                      let rec read () =
                        check();
                        match (Marshal.from_channel input : tokens Int_map.t * tokens Int_map.t) with
                        | pre,post->add pre post;read ()
                        | exception End_of_file->() in
                      read ()))ranges)) in
              if not prepared then sequential index in
            let batch first jobs =
              let prepared=run_fragments jobs
                (fun ~check ~write i->
                  let body,map=fragments.(i) in
                  Out_channel.with_open_bin body (fun body->
                    Out_channel.with_open_bin map (fun map->
                      emit_event (first+i) (write body) (write map) (firings ~check (first+i)))))
                (fun()->for i=0 to jobs-1 do
                  let body,map=fragments.(i) in append body channel;append map mapping
                 done) in
              if not prepared then for i=0 to jobs-1 do sequential (first+i) done in
            let rec batches first =
              if first<size then match ranges.(first) with
              | Some ranges->split_event first ranges;batches (first+1)
              | None->
                let jobs=ref 1 in
                while !jobs<lanes && first+ !jobs<size && ranges.(first+ !jobs)=None do incr jobs done;
                batch first !jobs;batches (first+ !jobs) in
            batches 0)
        end);
      emit "</page><toolspecific tool=\"mcc-unfolder\" version=\"native\"><places>\n";
      Array.iteri(fun p (place:place)->
        if p<plan.original_places then begin
          fmt "<place id=\"%s\">\n" (escape place.id);
          each_rank p place (fun rank->fmt "<name>%s</name>\n" (place_id p rank));
          emit "</place>\n"
        end)model.places;
      emit "</places><transitions>\n";
      (* Spooling keeps the transition identifiers out of the OCaml heap. The
         file can only be opened as a PNML document once the map is complete. *)
      In_channel.with_open_bin spool (fun mapping->
          let buffer=Bytes.create 65536 in
          let rec copy()=
            check();
            let size=input mapping buffer 0 (Bytes.length buffer) in
            if size>0 then begin
              (* Both the temporary mapping and its copy exist until export
                 completes, so charge the copy against the same budget. *)
              if size>max_bytes - !written then raise(Output_limit(!written+size));
              output_substring channel (Bytes.unsafe_to_string buffer) 0 size;
              written:= !written+size;
              copy()
            end in
          copy());
      emit "</transitions>";
      if plan.factors<>[] then begin
        emit "<auxiliary-places>";
        for p=plan.original_places to Array.length model.places-1 do
          fmt "<place id=\"%s\"/>" (place_id p 0)
        done;
        fmt "</auxiliary-places><binding-factorization transitions=\"%d\">"
          (Array.fold_left (+) 0 emitted);
        List.iter(fun (factor:Parametric.factor)->
          fmt "<event id=\"%s\" variables=\"%d\" original=\"%s\" emitted=\"%d\"/>"
            (escape model.events.(factor.event).id) (List.length factor.reads)
            (Z.to_string (Z.mul factor.multiplier (Z.of_int emitted.(factor.event))))
            emitted.(factor.event))plan.factors;
        emit "</binding-factorization>"
      end;
      emit "</toolspecific></net></pnml>\n")
