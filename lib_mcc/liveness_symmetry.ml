(* Liveness's default examination asks whether every transition is live from
   every reachable marking. Certified Petri automorphisms preserve this
   global obligation, so one transition per orbit is enough. *)
let representatives ~check (net:Petri.t) =
  let transitions=net.transitions and count=Array.length net.transitions in
  let parent=Array.init count Fun.id in
  let rec root i=if parent.(i)=i then i else begin parent.(i)<-root parent.(i);parent.(i) end in
  let union a b=let a=root a and b=root b in if a<>b then parent.(max a b)<-min a b in
  let by_incidence=Hashtbl.create (2*count+1) in
  Array.iteri(fun i (tr:Petri.transition)->
    check();
    let indices=Option.value ~default:[] (Hashtbl.find_opt by_incidence (tr.pre,tr.post)) in
    Hashtbl.replace by_incidence (tr.pre,tr.post) (i::indices))transitions;
  Hashtbl.iter(fun _ indices->match indices with []->()|first::rest->List.iter(union first)rest)by_incidence;
  let observed=Array.make(Array.length net.places)false in
  let stop=Unix.gettimeofday()+.0.5 in
  let detect_check()=check();if Unix.gettimeofday()>stop then raise Exit in
  let families=try Symmetry.detect_coupled ~check:detect_check ~observed net with Exit->[] in
  List.iter(fun (family:Symmetry.family)->
    check();
    if Array.length family.members=2 && Array.length family.members.(0)=Array.length family.members.(1) then begin
      let places=Array.init(Array.length net.places)Fun.id in
      Array.iteri(fun slot left->
        let right=family.members.(1).(slot) in
        if left>=0 && left<Array.length places && right>=0 && right<Array.length places then begin
          places.(left)<-right;places.(right)<-left
        end
      )family.members.(0);
      Array.iteri(fun i (tr:Petri.transition)->
        check();
        let map arcs=List.map(fun (place,weight)->places.(place),weight)arcs
          |> List.sort compare in
        let key=map tr.pre,map tr.post in
        Option.iter (List.iter (union i)) (Hashtbl.find_opt by_incidence key)
      )transitions
    end)families;
  let representatives=Hashtbl.create count in
  Array.iteri(fun i (tr:Petri.transition)->
    let r=root i in
    if not(Hashtbl.mem representatives r) then Hashtbl.add representatives r tr.id
  )transitions;
  Hashtbl.to_seq_values representatives |> List.of_seq |> List.sort String.compare
