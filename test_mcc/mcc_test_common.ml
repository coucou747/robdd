open Lib_mcc

(* Direct unit tests initialize the native manager before the MCC solver
   can configure its memory budget. Keep an explicit override available. *)
let strategy_history value =
 let open Yojson.Safe.Util in
 to_list value |> List.map(fun choice->member "reason" choice,member "options" choice)

let () =
  if Sys.getenv_opt "ROBDD_C68MT_MEMORY_LIMIT"=None then
    Unix.putenv "ROBDD_C68MT_MEMORY_LIMIT" "2GiB"

module B=Robdds.C68MT.Make(struct let workers=1 let segments=64 end)(Symbolic.V)
module S=Symbolic.Make(B)
module P=Property.Make(B)
let expect_status status f=try ignore(f());failwith "expected failure" with Status.Error(s,_) when s=status->()
let temp text f=let p=Filename.temp_file "mcc-test" ".xml" in
 Fun.protect ~finally:(fun()->Sys.remove p) (fun()->let ch=open_out p in output_string ch text;close_out ch;f p)
let wrap body="<pnml xmlns='http://www.pnml.org/version-2009/grammar/pnml'><net id='n' type='http://www.pnml.org/version-2009/grammar/ptnet'><page id='page'>"^body^"</page></net></pnml>"
let compare ?(encodings=["binary";"one-hot"]) ?(order="transition-interleaved")
 ?(relations=["local";"partitioned";"global"]) ?(relation_group_divisor=2) net bound =
 let graph=Explicit.explore ~bound net in
 List.iter(fun representation->List.iter(fun encoding->List.iter(fun relation->List.iter(fun strategy->
  if List.mem relation ["local";"partitioned"] || List.mem strategy ["bfs-frontier";"bfs-reached"] then begin
  let config={Config.defaults with bounds="uniform";bound;encoding;order;strategy;relation;relation_group_divisor;representation;workers=1} in
  let model=S.Compile.compile net config in
  let reached=S.Explore.explore model in
  if B.count_exact (S.Model.vars model) reached<>string_of_int(Array.length graph.states) then failwith(Printf.sprintf "%s %s %s %s: got %s expected %d" encoding representation relation strategy (B.count_exact (S.Model.vars model) reached) (Array.length graph.states));
  let oracle=S.Arithmetic.any(Array.to_list(Array.map(S.Model.marking model) graph.states)) in
  assert(B.equals reached oracle);
  if strategy="bfs-frontier" && relation="local" then begin
    let ids=Array.to_list(Array.map(fun (p:Petri.place)->p.id)net.places) in
    let constants=[Z.minus_one;Z.zero;bound;Z.succ(Z.mul bound (Z.of_int(List.length ids)))] in
    let formulas=List.concat_map(fun n->[Property.Le(Property.Tokens ids,Property.Constant n);Property.Le(Property.Constant n,Property.Tokens ids)])constants in
    let formulas=Property.Fireable(Array.to_list(Array.map(fun (t:Petri.transition)->t.id)net.transitions))::formulas in
    List.iter(fun formula->
      let expected=Array.to_list(Array.map(fun marking->if Property.atom net marking formula then S.Model.marking model marking else B.f)graph.states) |> S.Arithmetic.any in
      assert(B.equals expected (P.evaluate ~check:(fun()->()) model reached formula)))formulas
  end;

  let dead=Array.to_list(Array.mapi(fun i edges->if edges=[] then S.Model.marking model graph.states.(i) else B.f) graph.edges) |> S.Arithmetic.any in
  assert(B.equals dead (S.Image.deadlocks model reached));
  (match S.Witness.witness model ~reached ~target:dead with
   | None->assert(B.equals dead B.f)
   | Some(transitions,markings)->
     assert(List.hd markings=Petri.initial net);
     let rec replay states steps=match states,steps with
      | a::(b::_ as rest),id::ids->assert(Petri.fire(Petri.transition net id)a=b);replay rest ids
      | [last],[]->assert(Petri.successors net last=[])
      | _->failwith "invalid witness length" in replay markings transitions);

  Array.iteri(fun i marking->
    let state=S.Model.marking model marking in
    let expected=List.map(fun (_,j)->S.Model.marking model graph.states.(j)) graph.edges.(i) |> S.Arithmetic.any in
    assert(B.equals (S.Image.post model state) expected);
    let pred=Array.to_list(Array.mapi(fun j es->if List.exists(fun (_,target)->target=i) es then S.Model.marking model graph.states.(j) else B.f) graph.edges) |> S.Arithmetic.any in
    assert(B.equals (B.(&&&) reached (S.Image.pre model state)) pred);
    if strategy="bfs-frontier" then
      List.iter(fun source->
        assert(B.equals (S.Image.pre ~source model state) (B.(&&&) source pred)))
        [(S.Model.initial model);B.(&&&) reached (B.not' (S.Model.initial model));state]) graph.states
 end) ["bfs-frontier";"bfs-reached";"chaining";"delta-worklist";"block-closure";"block-delta";"hierarchical-closure"]) relations) encodings) ["auto";"relation"]
