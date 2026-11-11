module P=Chess.Optimal_play
let info ?distance ?(terminal=false) result=P.{result;distance;terminal}
let ()=
  (* Les distances décident sans changer l'ordre des coups équivalents. *)
  let evaluate=function
    | 0 -> info ~distance:3 P.Win
    | 1 | 5 -> info ~distance:2 P.Lose
    | 2 -> info ~distance:4 P.Lose
    | 3 -> info P.Draw | _ -> info P.Unknown in
  let choices _=[2;1;3;5;4] in
  let best=P.best_moves ~evaluate ~moves:choices ~destination:Fun.id in
  assert (best 0=Some [1;5]);
  let evaluate=function
    | 0 -> info ~distance:5 P.Lose | 1 -> info ~distance:4 P.Win
    | 2 -> info ~distance:2 P.Win | _ -> info P.Draw in
  assert (P.best_moves ~evaluate ~moves:(fun _ -> [2;1;3]) ~destination:Fun.id 0=Some [1]);
  let evaluate=function 0 -> info P.Win | 1 | 2 -> info P.Lose | _ -> info P.Unknown in
  assert (P.best_moves ~evaluate ~moves:(fun _ -> [2;1;3]) ~destination:Fun.id 0=Some [2;1]);
  let evaluate=function 0 | 1 -> info P.Draw | 2 -> info P.Win | _ -> info P.Unknown in
  assert (P.best_moves ~evaluate ~moves:(fun _ -> [2;1;3]) ~destination:Fun.id 0=Some [1]);
  let forbidden _=failwith "un terminal/inconnu ne doit pas développer de coups" in
  assert (P.best_moves ~evaluate:(fun _ -> info P.Unknown) ~moves:forbidden ~destination:Fun.id 0=None);
  assert (P.best_moves ~evaluate:(fun _ -> info ~terminal:true ~distance:0 P.Lose)
    ~moves:forbidden ~destination:Fun.id 0=Some []);
  (* Une identité logique peut ignorer les métadonnées de la position. *)
  let line=P.principal_variation ~visited:(P.list_visited ~equal:(fun (a,_) (b,_) -> a=b) ())
    ~best_moves:(fun (state,step) -> Some [1-state,step+1]) ~destination:Fun.id (0,0) in
  assert (line=Some ([1,1;0,2],true));
  let run best=P.principal_variation ~visited:(P.hashed_visited ()) ~best_moves:best ~destination:Fun.id 0 in
  assert (run (function 0 -> Some [1;2] | 1 -> Some [] | _ -> assert false)=Some ([1],false));
  assert (run (function 0 -> Some [1] | _ -> None)=None);
  assert (run (fun _ -> Some [])=Some ([],false));
  assert (run (fun _ -> Some [0])=Some ([0],true))

module Var=struct
  type t=int
  let compare=Int.compare
  let equal=Int.equal
  let pp=Format.pp_print_int
  let index i=7-i
end
module type Factory=functor(V:Robdds.Intf.IndexedVariable) -> Robdds.Intf.S with type var=V.t
module Check(F:Factory)=struct
  module B=F(Var)
  module Pred=Chess.Minimax_predecessors.Make(B)
  open B
  let atom n=conj (List.init 3 (fun bit -> assertvar bit (n land (1 lsl bit)<>0)))
  let any=function [] -> f | xs -> disj xs
  let pre edges target=any (List.filter_map (fun (a,b) ->
    if fetch (fun bit -> b land (1 lsl bit)<>0) target then Some (atom a) else None) edges)
  let run ()=
    let valid=any (List.map atom [0;1;2]) in
    let target before=Pred.of_target ~before ~valid ~winning:(atom 1) ~losing:(atom 0) in
    let internal=target (pre [0,0;1,1;2,1;3,3;5,2]) in
    let exits=target (pre [1,2;4,0]) in
    let incoming=Pred.union [internal;exits] in
    let next=Pred.advance ~winning_domain:(any (List.init 6 atom))
      ~losing_domain:(any (List.map atom [0;1;2;4;5])) {winning=f;losing=f} incoming in
    assert (equals next.winning (any [atom 0;atom 4]));
    assert (equals next.losing (atom 2));
    (* Le successeur illégal 3 ne figure pas dans le complément du domaine. *)
    assert (not (fetch (fun bit -> 3 land (1 lsl bit)<>0) incoming.escaping_move));
    let empty=Pred.union [] in
    let stable=Pred.advance ~winning_domain:f ~losing_domain:f next empty in
    assert (equals stable.winning next.winning && equals stable.losing next.losing)
end
module Plain=Check(Robdds.Plain.Make)
module C68=Check(Robdds.C68.Make)
let ()=Plain.run ();C68.run ()
