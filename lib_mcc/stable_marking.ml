(* A lower bound on reachable behavior is enough to refute StableMarking.
   Execute the forks once, then keep the other groups fixed while exploring
   one, two or three groups. Every explored firing is a firing of the net. *)

type proof = {
  startup : string list;
  groups : int;
  pairs : int;
  triples : int;
  visited : int;
}

exception Unsupported_shape

let prove ~check (net:Petri.t) =
  let unit_arcs arcs=List.map(fun (place,weight)->
    if not(Z.equal weight Z.one) then raise Unsupported_shape;
    place)arcs in
  try
    let transfers=ref [] and forks=ref [] and rendezvous=ref [] in
    Array.iter(fun (event:Petri.transition)->
      check();
      match unit_arcs event.pre,unit_arcs event.post with
      | [_],[_]->transfers:=event::!transfers
      | [a],[b;c]->forks:=(a,b,c,event.id)::!forks
      | [a;b],[c;d]->rendezvous:=(a,b,c,d)::!rendezvous
      | _->raise Unsupported_shape
    )net.transitions;
    if !rendezvous=[] then raise Unsupported_shape;
    let place_count=Array.length net.places in
    let unit_net={net with transitions=Array.of_list !transfers} in
    let partition=Problem_graph.certify_independence ~check unit_net in
    let owners=partition.place_component and groups=partition.component_count in
    let places=Array.make groups [] in
    Array.iteri(fun p group->places.(group)<-p::places.(group))owners;
    let places=Array.map Array.of_list places in
    let position=Array.make place_count 0 in
    Array.iter (Array.iteri(fun i p->position.(p)<-i))places;
    let remaining=Array.map Array.length places and uncovered=ref place_count in
    let covered=Array.make place_count false in
    let mark p=
      if not covered.(p) then begin
        covered.(p)<-true;
        let group=owners.(p) in
        remaining.(group)<-remaining.(group)-1;
        decr uncovered
      end in
    let move a b=if a<>b then (mark a;mark b) in
    let marking=Petri.initial net in
    let forks=Array.of_list(List.rev !forks) in
    let readers=Array.make place_count [] in
    Array.iteri(fun i (a,_,_,_)->readers.(a)<-i::readers.(a))forks;
    let used=Array.make (Array.length forks) false and queued=Array.make (Array.length forks) false in
    let pending=Queue.create() and startup=ref [] in
    let enable p=
      if Z.sign marking.(p)>0 then
        List.iter(fun i->if not used.(i) && not queued.(i) then begin
          queued.(i)<-true;Queue.add i pending
        end)readers.(p) in
    Array.iteri(fun p _->check();enable p)marking;
    while not(Queue.is_empty pending) do
      check();
      let i=Queue.take pending in
      queued.(i)<-false;
      let a,b,c,id=forks.(i) in
      if Z.sign marking.(a)>0 then begin
        used.(i)<-true;
        marking.(a)<-Z.pred marking.(a);
        marking.(b)<-Z.succ marking.(b);
        marking.(c)<-Z.succ marking.(c);
        (* A shared pre/post place keeps its count during this firing. *)
        if a<>b && a<>c then mark a;
        if b<>a then mark b;
        if c<>a then mark c;
        startup:=id::!startup;
        enable b;enable c
      end
    done;
    let seed=Array.map(fun ps->
      let token=ref None in
      Array.iter(fun p->
        check();
        if not(Z.equal marking.(p) Z.zero) then begin
          if Option.is_some !token || not(Z.equal marking.(p) Z.one) then raise Unsupported_shape;
          token:=Some p
        end)ps;
      !token)places in
    let unary=Array.make place_count [] in
    List.iter(fun (event:Petri.transition)->
      match event.pre,event.post with
      | [a,_],[b,_]->unary.(a)<-b::unary.(a)
      | _->assert false)!transfers;
    let sync=Hashtbl.create 128 in
    let neighbors=Array.make groups [] in
    List.iter(fun (a,b,c,d)->
      check();
      let order a b=if owners.(a)<owners.(b) then a,b else b,a in
      let a,b=order a b and c,d=order c d in
      let g=owners.(a) and h=owners.(b) in
      if g=h || owners.(c)<>g || owners.(d)<>h then raise Unsupported_shape;
      match seed.(g),seed.(h) with
      | Some _,Some _->
        let guards=match Hashtbl.find_opt sync (g,h) with
          | Some guards->guards
          | None->
            let guards=Hashtbl.create 16 in
            Hashtbl.add sync (g,h) guards;
            neighbors.(g)<-h::neighbors.(g);
            neighbors.(h)<-g::neighbors.(h);
            guards in
        let post=Option.value ~default:[] (Hashtbl.find_opt guards (a,b)) in
        Hashtbl.replace guards (a,b) ((c,d)::post)
      | _->())!rendezvous;
    let pairs=ref 0 and triples=ref 0 and visited=ref 0 in
    let explore ?target group_list =
      check();
      let scope=Array.of_list group_list in
      let unfinished ()=match target with
        | Some g->remaining.(g)>0
        | None->Array.exists(fun g->remaining.(g)>0)scope in
      if unfinished () && Array.for_all(fun g->Option.is_some seed.(g))scope then begin
        let limit=131_072 in
        let strides=Array.make (Array.length scope) 0 in
        let size=ref 1 in
        Array.iteri(fun i g->
          strides.(i)<- !size;
          let width=Array.length places.(g) in
          if !size>limit/width then size:=limit+1 else size:= !size*width)scope;
        if !size<=limit then begin
          if Array.length scope=2 then incr pairs;
          if Array.length scope=3 then incr triples;
          let length=Array.length scope in
          let links=ref [] in
          for i=0 to length-1 do
            for j=i+1 to length-1 do
              let a,b=if scope.(i)<scope.(j) then i,j else j,i in
              Option.iter(fun guards->links:=(a,b,guards)::!links)
                (Hashtbl.find_opt sync (scope.(a),scope.(b)))
            done
          done;
          let stack=Array.make !size 0 and seen=Bytes.make !size '\000' and top=ref 0 in
          let push key=
            if Bytes.get seen key='\000' then begin
              Bytes.set seen key '\001';stack.(!top)<-key;incr top
            end in
          let root=ref 0 in
          Array.iteri(fun i g->root:= !root+position.(Option.get seed.(g))*strides.(i))scope;
          push !root;
          let current=Array.make length 0 in
          while !top>0 && unfinished () do
            check();
            incr visited;
            decr top;
            let key=stack.(!top) in
            Array.iteri(fun i g->
              let ps=places.(g) in
              current.(i)<-ps.((key/strides.(i)) mod Array.length ps))scope;
            let change i dst=(position.(dst)-position.(current.(i)))*strides.(i) in
            Array.iteri(fun i src->
              List.iter(fun dst->move src dst;push (key+change i dst))unary.(src))current;
            List.iter(fun (i,j,guards)->
              match Hashtbl.find_opt guards (current.(i),current.(j)) with
              | None->()
              | Some posts->List.iter(fun (a,b)->
                move current.(i) a;move current.(j) b;
                push (key+change i a+change j b))posts
            )!links
          done
        end
      end in
    Array.iteri(fun g _->explore [g])places;
    Hashtbl.to_seq_keys sync |> List.of_seq |> List.sort compare
    |> List.iter(fun (g,h)->explore [g;h]);
    (* Favor neighbors whose synchronization directly changes an uncovered
       place. Try a bounded number of neighbors for highly connected groups. *)
    Array.iteri(fun g adjacent->
      check();
      if remaining.(g)>0 then begin
        let hits h=
          let is_uncovered p=owners.(p)=g && not covered.(p) in
          let key=if g<h then g,h else h,g in
          Hashtbl.fold(fun (a,b) posts score->
            List.fold_left(fun score (c,d)->
              if List.exists is_uncovered [a;b;c;d] then score+1 else score)score posts
          )(Hashtbl.find sync key)0 in
        let adjacent=List.map(fun h->(-hits h,h))adjacent |> List.sort compare |> List.take 24 in
        let rec try_pairs = function
          | []->()
          | (_,h)::rest when remaining.(g)>0->
            List.iter(fun (_,k)->if remaining.(g)>0 then explore ~target:g [g;h;k])rest;
            try_pairs rest
          | _->() in
        try_pairs adjacent
      end)neighbors;
    if !uncovered=0 then Some {
      startup=List.rev !startup;groups=Array.fold_left(fun n p->if Option.is_some p then n+1 else n)0 seed;
      pairs= !pairs;triples= !triples;visited= !visited
    } else None
  with Unsupported_shape->None
