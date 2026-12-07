open Model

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

let write ~check ~max_bytes model channel =
  (* A place with identical input and output inscriptions for every event
     keeps its initial multiset. Join against that multiset before trying
     other colors, and omit its permanently empty places. *)
  let static=Array.mapi(fun place _->check();constant_marking model place)model.places in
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
      let next_arc=ref 0 in
      let arc from into weight =
        incr next_arc;
        fmt "<arc id=\"a%d\" source=\"%s\" target=\"%s\">" !next_arc from into;
        if not(Z.equal weight Z.one) then fmt "<inscription><text>%s</text></inscription>" (Z.to_string weight);
        emit "</arc>\n" in
      Out_channel.with_open_bin spool (fun mapping->
          let map format=Printf.ksprintf (output mapping) format in
          Array.iteri(fun index event->
              map "<transition id=\"%s\">\n" (escape event.id);
              let binding=ref 0 in
              let plan=plans.(index) in
              let required=List.filter(fun (p,_,_)->static.(p))plan.required
                |> List.stable_sort(fun (p,_,_) (q,_,_)->Int.compare counts.(p) counts.(q)) in
              Simulation.each_binding ~check model {plan with required} initial (fun env->
                  let pre=Bindings.bags ~check env event.inputs in
                  let static_pre=Int_map.filter(fun p _->static.(p))pre in
                  if Simulation.enabled initial static_pre then begin
                    let id=transition_id index !binding in
                    incr binding;
                    fmt "<transition id=\"%s\"/>\n" id;
                    map "<name>%s</name>\n" id;
                    Int_map.iter(fun p->Int_map.iter(fun rank w->arc (place_id p rank) id w))pre;
                    Int_map.iter(fun p->Int_map.iter(fun rank w->arc id (place_id p rank) w))
                      (Bindings.bags ~check env event.outputs)
                  end);
              map "</transition>\n")model.events);
      emit "</page><toolspecific tool=\"mcc-unfolder\" version=\"native\"><places>\n";
      Array.iteri(fun p (place:place)->
          fmt "<place id=\"%s\">\n" (escape place.id);
          each_rank p place (fun rank->fmt "<name>%s</name>\n" (place_id p rank));
          emit "</place>\n")model.places;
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
      emit "</transitions></toolspecific></net></pnml>\n")
