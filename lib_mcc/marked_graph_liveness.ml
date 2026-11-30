type t =
  | Firing_order of int list
  | Unmarked_cycle of int list

(* Every directed circuit conserves its token sum. If an initially empty
   circuit exists, its transitions can never be the first to fire on it.
   Otherwise, at every reachable marking the empty places form a DAG.
   Firing each transition once in its topological order is possible: an
   input either already had a token or just received one from its producer,
   and only the current transition can consume it. *)
let prove ~check (net : Petri.t) =
  Option.map (fun (producer,consumer)->
    let transitions=Array.length net.transitions in
    let incoming=Array.make transitions 0 and outgoing=Array.make transitions [] in
    Array.iteri(fun p (place:Petri.place)->
      check();
      if Z.equal place.initial Z.zero then begin
        let source=producer.(p) and target=consumer.(p) in
        incoming.(target)<-incoming.(target)+1;
        outgoing.(source)<-p::outgoing.(source)
      end
    )net.places;
    let ready=Queue.create() in
    Array.iteri(fun t count->if count=0 then Queue.push t ready)incoming;
    let ordered=ref [] in
    while not(Queue.is_empty ready) do
      check();
      let t=Queue.pop ready in
      ordered:=t::!ordered;
      List.iter(fun p->
        let target=consumer.(p) in
        incoming.(target)<-incoming.(target)-1;
        if incoming.(target)=0 then Queue.push target ready
      )outgoing.(t)
    done;
    match Array.find_index (fun count->count>0) incoming with
    | None->Firing_order(List.rev !ordered)
    | Some remaining->
      let predecessor=Array.make transitions (-1) in
      Array.iteri(fun t places->
        check();
        if incoming.(t)>0 then
          List.iter(fun p->predecessor.(consumer.(p))<-p)places
      )outgoing;
      let previous t=producer.(predecessor.(t)) in
      let cursor=ref remaining in
      for _=1 to transitions do check();cursor:=previous !cursor done;
      let start= !cursor in
      let rec collect acc t =
        check();
        let acc=predecessor.(t)::acc and prior=previous t in
        if prior=start then acc else collect acc prior in
      Unmarked_cycle(collect [] start)
  )(Petri.unit_marked_graph ~check net)

let verdict = function Firing_order _->true | Unmarked_cycle _->false

let to_json (net:Petri.t) proof =
  let details=match proof with
    | Firing_order order->"initial_firing_order",
      List.map (fun t->`String net.transitions.(t).id) order
    | Unmarked_cycle cycle->"unmarked_cycle",
      List.map (fun p->`String net.places.(p).id) cycle in
  let label,items=details in
  `Assoc["kind",`String "marked_graph_liveness";label,`List items]
