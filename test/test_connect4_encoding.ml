open Connect4
module Tests(B:Robdds.Intf.S with type var=Case.t) = struct
let all = function [] -> B.t | xs -> B.conj xs
let assignment_formula vars get = all (List.map (fun v -> B.assertvar v (get v)) vars)
let boards w h =
  let columns = let rec go n = if n=0 then [[]] else
    let tails=go (n-1) in List.concat_map (fun tail -> [true::tail;false::tail]) tails in
    List.concat (List.init (h+1) (fun n -> List.map (fun xs ->
      Array.init h (fun y -> if y<n then Some (List.nth xs y) else None)) (go n))) in
  let rec go n = if n=0 then [[]] else List.concat_map (fun tail ->
    List.map (fun c -> Array.copy c::tail) columns) (go (n-1)) in
  List.map Array.of_list (go w)
let key cells = String.concat "/" (Array.to_list (Array.map (fun col ->
  String.init (Array.length col) (fun y -> match col.(y) with None->'.' | Some true->'X' | Some false->'O')) cells))
let keys xs=List.sort_uniq String.compare (List.map key xs)
let won cells k color =
  let w=Array.length cells and h=Array.length cells.(0) in
  let yes=ref false in
  for x=0 to w-1 do for y=0 to h-1 do
    List.iter (fun (dx,dy) ->
      let valid=ref true in
      for d=0 to k-1 do
        let a=x+d*dx and b=y+d*dy in
        if a<0 || a>=w || b<0 || b>=h || cells.(a).(b)<>Some color then valid:=false
      done;
      if !valid then yes:=true) [1,0;0,1;1,1;1,-1]
  done done; !yes
let full cells=Array.for_all (Array.for_all Option.is_some) cells
let terminal cells k=won cells k true || won cells k false || full cells
let successors cells color =
  Array.to_list (Array.mapi (fun x col ->
    match Array.to_list col |> List.find_index Option.is_none with
    | None -> None
    | Some y -> let next=Array.map Array.copy cells in next.(x).(y)<-Some color; Some next) cells)
  |> List.filter_map Fun.id
let decoded (module E:Encoding.S) w h copy value =
  let result=ref [] in
  B.iter (fun li -> match E.decode w h copy (fun v -> List.assoc v li) with
    | None -> failwith "invalid symbolic state" | Some c -> result:=c::!result) (E.variables w h copy) value;
  keys !result
let representation (module E:Encoding.S) w h =
  let module P=E.Make(B) in
  let physical=boards w h in
  let module R=Rules.Make(E)(B) in
  let domain,_,_,_,_,_,_=R.create true w h 2 in
  assert (B.count (E.variables w h 0) domain=List.length physical);
  List.iter (fun cells ->
    let get=E.assignment cells 0 in
    assert (E.decode w h 0 get=Some cells);
    assert (B.fetch get (P.domain w h 0))) physical;
  assert (E.decode w h 0 E.empty_assignment=Some (Array.make_matrix w h None));
  assert (B.fetch E.empty_assignment (P.empty w h 0));
  List.iter (fun copy ->
    let vars=E.variables w h copy in
    assert (List.length vars=List.length (E.variables w h 0));
    List.iter (fun cells ->
      let value=assignment_formula (E.variables w h 0) (E.assignment cells 0) in
      let renamed=B.rename_variables (B.VarsMap.from_list (E.renaming w h 0 copy)) value in
      assert (decoded (module E) w h copy renamed=[key cells])) physical) [1;2]
let transitions (module E:Encoding.S) w h k =
  let module R=Rules.Make(E)(B) in
  let _,_,_,_,_,_,transition=R.create true w h k in
  List.iter (fun color ->
    let relation=transition 0 1 color in
    List.iter (fun cells ->
      let before=assignment_formula (E.variables w h 1) (E.assignment cells 1) in
      let next=B.and_exists (B.VarsSet.from_list (E.variables w h 1)) relation before in
      assert (decoded (module E) w h 0 next=keys (successors cells color))) (boards w h)) [true;false]
let partitioned_transitions (module E:Encoding.S) w h k =
  let module R=Rules.Make(E)(B) in
  let _,_,_,_,_,_,single=R.create true w h k in
  let _,_,_,_,_,_,partitioned=R.create_with_tables ~col_tables:true true w h k in
  List.iter (fun color ->
    let parts=partitioned 0 1 color in
    assert (List.length parts=w && B.equals (B.disj parts) (single 0 1 color));
    List.iteri (fun x relation ->
      List.iteri (fun other r -> if x<>other then assert (B.equals (B.(&&&) relation r) B.f)) parts;
      List.iter (fun cells ->
        let before=assignment_formula (E.variables w h 1) (E.assignment cells 1) in
        let next=B.and_exists (B.VarsSet.from_list (E.variables w h 1)) relation before in
        let expected=List.filter (fun board -> board.(x)<>cells.(x)) (successors cells color) in
        assert (decoded (module E) w h 0 next=keys expected)) (boards w h)) parts
  ) [true;false]
let solve ?(symbolic_method="rename") ?(col_tables=false) (module E:Encoding.S) strategy w h k =
  let module O=struct let strategy=strategy let copies=Robdds.Quotient.copies strategy let col_tables=col_tables let symbolic_method=symbolic_method end in
  let module S=Solver.Make_with_symbolic_method(E)(B)(O) in
  let _,_,layers,(win,loss,draw),_=S.benchmark true w h k in
  List.iter (fun (relations,_,_,_,_) -> assert (List.length relations=(if col_tables then w else 1))) layers;
  let outcomes=List.map (decoded (module E) w h 0) [win;loss;draw] in
  let layers=List.rev_map (fun (_,s,win,l,d)->List.map (decoded (module E) w h 0) [s;win;l;d]) layers in
  layers,outcomes
let oracle w h k =
  let empty=Array.make_matrix w h None in
  let rec layers current color acc =
    let next=List.concat_map (fun c -> if terminal c k then [] else successors c color) current in
    let table=Hashtbl.create 100 in List.iter (fun c->Hashtbl.replace table (key c) c) next;
    let next=Hashtbl.to_seq_values table |> List.of_seq in
    let acc=current::acc in
    if next=[] then List.rev acc else layers next (not color) acc in
  let levels=layers [empty] true [] in
  let classified=Array.make 3 [] and memo=Hashtbl.create 100 in
  let rec outcome cells color =
    if won cells k true then 0 else if won cells k false then 1 else if full cells then 2 else
    match Hashtbl.find_opt memo (key cells) with Some x->x | None ->
      let choices=List.map (fun c->outcome c (not color)) (successors cells color) in
      let mine=if color then 0 else 1 in
      let value=if List.mem mine choices then mine else if List.mem 2 choices then 2 else 1-mine in
      Hashtbl.add memo (key cells) value; value in
  let rows=List.mapi (fun ply states ->
    let cells=Array.make 4 [] in
    List.iter (fun c ->
      let slot=if won c k (ply mod 2=1) then 1 else if won c k (ply mod 2=0) then 2
        else if full c then 3 else 0 in
      cells.(slot)<-c::cells.(slot);
      if slot=0 then (let result=outcome c (ply mod 2=0) in classified.(result)<-c::classified.(result))) states;
    Array.to_list (Array.map keys cells)) levels in
  (* Solver retains an empty final layer when no terminal move is possible. *)
  let rows=if List.exists ((<>) []) (List.hd (List.rev rows) |> List.tl) then rows else rows @ [[[];[];[];[]]] in
  rows,Array.to_list (Array.map keys classified)
let indexing (module E:Encoding.S) copies =
  let module I=E.Indexed_with_copies(struct let width=3 let height=2 end)(struct let copies=copies end) in
  let vars=List.concat (List.init copies (E.variables 3 2)) |> List.sort I.compare in
  let n=List.length vars in
  List.iteri (fun i v->assert (I.index v=n-1-i)) vars

let () =
  List.iter (fun copies -> indexing (module Encoding.Classic) copies;
    indexing (module Encoding.Bock) copies;
    indexing (module Encoding.Bock_columns) copies) [2;3];
  let module R=Rules.Make(Encoding.Bock)(B) in
  assert (try ignore (R.create false 2 2 2); false with Invalid_argument _ -> true);
  representation (module Encoding.Classic) 2 3;
  representation (module Encoding.Bock) 2 3;
  representation (module Encoding.Bock_columns) 2 3;
  let module P=Encoding.Bock.Make(B) in
  assert (not (B.fetch (fun _->false) (P.domain 2 3 0)));
  (* Enumerate every physical bit pattern, including invalid zero columns. *)
  let vars=Encoding.Bock.variables 2 3 0 in
  let seen=Hashtbl.create 256 in
  for mask=0 to 255 do
    let get v=let rec find i=function []->assert false | a::tl->if a=v then mask land (1 lsl i)<>0 else find (i+1) tl in find 0 vars in
    match Encoding.Bock.decode 2 3 0 get with
    | None -> assert (not (B.fetch get (P.domain 2 3 0)))
    | Some cells -> assert (not (Hashtbl.mem seen (key cells))); Hashtbl.add seen (key cells) ();
      assert (List.for_all (fun v->get v=Encoding.Bock.assignment cells 0 v) vars)
  done;
  assert (Hashtbl.length seen=225);
  List.iter (fun encoding ->
    List.iter (fun (w,h,k) -> partitioned_transitions encoding w h k) [2,2,2;3,2,3;1,3,3])
    [(module Encoding.Classic);(module Encoding.Bock);(module Encoding.Bock_columns)];
  List.iter (fun (w,h,k) ->
    transitions (module Encoding.Classic) w h k;
    transitions (module Encoding.Bock) w h k;
    transitions (module Encoding.Bock_columns) w h k;
    let expected=oracle w h k in
    List.iter (fun strategy ->
      let actual=solve (module Encoding.Classic) strategy w h k in
      if actual<>expected then failwith (Printf.sprintf "Classic/oracle %dx%d align %d strategy %s"
        w h k (Robdds.Quotient.to_string strategy));
      assert (solve (module Encoding.Bock) strategy w h k=expected);
      assert (solve (module Encoding.Bock_columns) strategy w h k=expected);
      List.iter (fun encoding -> assert (solve ~col_tables:true encoding strategy w h k=expected))
        [(module Encoding.Classic);(module Encoding.Bock);(module Encoding.Bock_columns)])
      [Robdds.Quotient.Uncanonicalized;Transition;Project;Filter])
    [2,2,2;3,2,3;3,3,3;1,3,3;3,1,3;1,1,1];
  (* No machine word stores a board: even empty construction/decoding crosses 64 bits. *)
  let cells=Array.make_matrix 10 7 None in
  assert (List.length (Encoding.Bock.variables 10 7 0)=80);
  assert (Encoding.Bock.decode 10 7 0 Encoding.Bock.empty_assignment=Some cells);
  assert (B.fetch Encoding.Bock.empty_assignment (P.empty 10 7 0));
  print_endline "Connect4 encodings: oracle, bijection, transitions, layers and outcomes passed"

end

module Test_index (Order:Robdds.Intf.Variable with type t=Case.t) = struct
  include Order
  let indices =
    let variants=List.concat_map (fun copy -> Encoding.Classic.variables 10 8 copy) [0;1;2]
      |> List.sort compare in
    let total=List.length variants and indices=Hashtbl.create (List.length variants) in
    List.iteri (fun i v -> Hashtbl.add indices v (total-i-1)) variants;
    indices
  let index v=Hashtbl.find indices v
end
module Morton_index = Test_index(Case)
module Morton = Tests(Robdds.Table.Make(Morton_index))
module Columns = Tests(Robdds.Table.Make(Test_index(Encoding.Bock_columns.Variable)))

let () =
  (* Test the actual variable order, not merely its decoded solutions. *)
  List.iter (fun copies ->
    let module I=Encoding.Bock_columns.Indexed_with_copies
      (struct let width=5 let height=4 end)(struct let copies=copies end) in
    let sorted=List.concat (List.init copies (Encoding.Bock_columns.variables 5 4))
      |> List.sort Encoding.Bock_columns.Variable.compare in
    let expected=List.concat (List.init 5 (fun x ->
      List.concat (List.init 5 (fun y ->
        List.init copies (fun board -> Case.make board false x y))))) in
    assert (sorted=expected);
    List.iteri (fun i var -> assert (I.index var=List.length sorted-1-i)) sorted
  ) [2;3];
  assert (Encoding.Bock.Variable.compare (Case.make 0 false 0 4) (Case.make 0 false 1 0)>0);
  assert (Encoding.Bock_columns.Variable.compare (Case.make 0 false 0 4) (Case.make 0 false 1 0)<0)

(* Quantify each column separately: prevent a premature union of relations
   from silently turning the option back into one monolithic AndExistsFlip. *)
module Spy = struct
  include Robdds.Table.Make(Morton_index)
  let calls=ref 0
  let and_exists_flip vars map a b = incr calls; and_exists_flip vars map a b
end
let () =
  let calls col_tables =
    let module S=Solver.Make_with_transition_tables(Encoding.Classic)(Spy)(struct
      let strategy=Robdds.Quotient.Uncanonicalized let copies=2 let col_tables=col_tables
    end) in
    Spy.calls:=0;
    let report=S.perft true 2 2 2 in
    List.map (fun row -> row.S.ply,row.S.positions) report.layers,!Spy.calls in
  let mono,mono_calls=calls false and columns,column_calls=calls true in
  assert (mono=columns && mono_calls=3 && column_calls=6)

let () =
  List.iter (fun method_ -> List.iter (fun col_tables ->
    List.iter (fun (w,h,k) ->
      let expected=Morton.oracle w h k in
      List.iter (fun encoding ->
        assert (Morton.solve ~symbolic_method:method_ ~col_tables encoding Robdds.Quotient.Uncanonicalized w h k=expected))
        [(module Encoding.Classic);(module Encoding.Bock)];
      assert (Columns.solve ~symbolic_method:method_ ~col_tables (module Encoding.Bock_columns)
        Robdds.Quotient.Uncanonicalized w h k=expected))
      [2,2,2;3,2,3;3,3,3;1,3,3;3,1,3;1,1,1]) [false;true]) ["rename";"swap";"alternating"]
