(* Petit graphe résolu à la main : vérifie minimax, distances, cycles,
   captures nulles et recherche bornée indépendamment d'un encodage d'échecs. *)
module E = Chess.Endgames
module Var = struct
  type t = int * int
  let compare = Stdlib.compare
  let equal = (=)
  let pp f (bit,board) = Format.fprintf f "%d:%d" bit board
  let index (bit,board) = 7 - 2*bit - board
end
module type Factory = functor (V : Robdds.Intf.IndexedVariable) -> Robdds.Intf.S with type var = V.t
module Test (F : Factory) = struct
  module B = F(Var)
  type position = { turn : E.color; state : int }
  type move = position * position
  let vars board = List.init 4 (fun bit -> bit,board)
  let value board n = B.conj (List.init 4 (fun bit -> B.assertvar (bit,board) (n land (1 lsl bit) <> 0)))
  let white = [1;3;5;7;8] and black = [0;2;4;6;9]
  module G = struct
    type bdd = B.t
    type var = B.var
    type nonrec position = position
    type nonrec move = move
    let variables = function E.Current -> vars 0 | E.Next -> vars 1
    let valid turn = B.disj (List.map (value 0) (if turn = E.White then white else black))
    let black_in_check = value 0 0
    let active = B.not' (value 0 8)
    let relations turn =
      let edges = if turn = E.White then [1,0;3,2;5,4;5,0;7,6]
        else [2,1;4,1;4,3;6,1;6,7;9,8] in
      List.map (fun (a,b) -> B.((&&&) (value 0 a) (value 1 b))) edges
    let is_valid p = List.mem p.state (if p.turn = E.White then white else black)
    let turn p = p.turn
    let assignment p (bit,board) = assert (board=0); p.state land (1 lsl bit) <> 0
    let decode turn bindings =
      let state = List.fold_left (fun acc ((bit,_),v) -> if v then acc lor (1 lsl bit) else acc) 0 bindings in
      {turn;state}
    let move p next = p,next
    let destination = snd
    let compare_moves = Stdlib.compare
    let equal_positions = (=)
  end
  module S = E.Solver(B)(G)
  let p turn state = {turn;state}
  let dst = List.map (fun (_,next) -> next.state)
  let run () =
    let observed = ref [] in
    let limited = S.build ~max_plies:3 ~on_layer:(fun layer -> observed := layer :: !observed) () in
    assert (List.rev !observed = S.layer_counts limited);
    assert (not (S.complete limited));
    assert (S.outcome limited (p E.Black 0) = E.Mate_in 0);
    assert (S.outcome limited (p E.White 1) = E.Mate_in 1);
    assert (S.outcome limited (p E.Black 2) = E.Mate_in 2);
    assert (S.outcome limited (p E.White 3) = E.Mate_in 3);
    assert (S.outcome limited (p E.Black 4) = E.Unknown);
    assert (S.best_moves limited (p E.Black 4) = None);
    assert (S.exact_mates limited E.Black 4 = None);
    assert (S.outcome limited (p E.Black 9) = E.Draw);
    assert (dst (Option.get (S.best_moves limited (p E.Black 9))) = [8]);
    let line, repeated = Option.get (S.principal_variation limited (p E.White 3)) in
    assert (List.length line = 3 && not repeated);
    let report = S.build () in
    assert (S.complete report);
    assert (S.totals report = (3, Some 2, 3, Some 2));
    assert (S.count_only () = (3, Some 2, 3, Some 2));
    assert (S.outcome report (p E.Black 4) = E.Mate_in 4);
    assert (dst (Option.get (S.best_moves report (p E.Black 4))) = [3]);
    assert (dst (Option.get (S.best_moves report (p E.White 5))) = [0]);
    assert (S.outcome report (p E.White 7) = E.Draw);
    assert (S.outcome report (p E.Black 6) = E.Draw);
    let line, repeated = Option.get (S.principal_variation report (p E.White 7)) in
    assert (List.length line = 2 && repeated);
    let visited = ref [] in
    S.iter_positions E.White (fun p -> visited := p.state :: !visited) (Option.get (S.exact_mates report E.White 1));
    assert (List.sort Int.compare !visited = [1;5]);
    assert (try ignore (S.build ~max_plies:(-1) ()); false with Invalid_argument _ -> true);
    assert (try ignore (S.outcome report (p E.White 0)); false with Invalid_argument _ -> true);
    assert (try ignore (S.moves report (p E.White 0)); false with Invalid_argument _ -> true)
end
module Plain = Test(Robdds.Plain.Make)
module Table = Test(Robdds.Table.Make)
module C68 = Test(Robdds.C68.Make)
let () = Plain.run (); Table.run (); C68.run ()

module Multi(F:Factory)=struct
  module B=F(Var)
  module R=E.Retrograde(B)
  let atom board n=B.conj (List.init 3 (fun bit -> B.assertvar (bit,board) (n land (1 lsl bit) <> 0)))
  let any=function [] -> B.f | xs -> B.disj xs
  let domain=any (List.init 8 (atom 0))
  let pre edges target=any (List.filter_map (fun (a,b) ->
    if B.fetch (fun (bit,_) -> b land (1 lsl bit) <> 0) target then Some (atom 0 a) else None) edges)
  let run ()=
    let target_valid=any (List.init 3 (atom 0)) in
    let target={E.valid=target_valid;mate=atom 0 0;stalemate=atom 0 2;dead=B.f;
                lose=atom 0 0;win=atom 0 1;draw=atom 0 2} in
    let exits=[R.{target=(fun _ -> target);preimage=(fun _ -> pre [4,2;5,0;6,1;7,1])}] in
    let solve ?max_iterations ()=R.solve ?max_iterations ~valid:(fun _ -> domain)
      ~in_check:(fun _ -> atom 0 0) ~dead:(fun _ -> B.f)
      ~internal:(fun _ -> pre [1,0;2,1;3,3;7,3]) ~exits () in
    assert (not (solve ~max_iterations:0 ()).complete);
    let report=solve () in
    assert report.complete;
    List.iter (fun color ->
      let v=R.values report color in
      assert (B.equals v.win (any (List.map (atom 0) [1;5])));
      assert (B.equals v.lose (any (List.map (atom 0) [0;2;6])));
      assert (B.equals v.draw (any (List.map (atom 0) [3;4;7])));
      assert (B.equals domain B.(v.win ||| v.lose ||| v.draw))) [E.White;E.Black]
end
module Multi_plain=Multi(Robdds.Plain.Make)
module Multi_c68=Multi(Robdds.C68.Make)
let ()=Multi_plain.run ();Multi_c68.run ()

(* Une frontière externe doit transmettre sa vraie distance, même si les
   premières couches locales ne changent pas. *)
module Distances(F:Factory)=struct
  module B=F(Var)
  module R=E.Retrograde(B)
  let atom n=B.conj (List.init 4 (fun bit -> B.assertvar (bit,0) (n land (1 lsl bit)<>0)))
  let any=function [] -> B.f | xs -> B.disj xs
  let pre edges target=any (List.filter_map (fun (a,b) ->
    if B.fetch (fun (bit,_) -> b land (1 lsl bit)<>0) target then Some (atom a) else None) edges)
  let run ()=
    let valid=any (List.init 10 atom) in
    let target={E.valid=any (List.init 5 atom);mate=B.f;stalemate=atom 2;dead=B.f;
      win=any [atom 1;atom 3];lose=any [atom 0;atom 4];draw=atom 2} in
    let game=R.{target=(fun _ -> target);preimage=(fun _ -> pre [3,0;4,1;5,0;5,1;6,2;8,1;8,3;9,0;9,4])} in
    let internal _=pre [1,0;2,1;7,7] in
    let report=R.solve ~valid:(fun _ -> valid) ~in_check:(fun _ -> atom 0)
      ~dead:(fun _ -> B.f) ~internal ~exits:[game] () in
    let arc=R.{game;layers=(fun _ horizon ->
      {winning=any [(if horizon>=3 then atom 1 else B.f);(if horizon>=9 then atom 3 else B.f)];
       losing=any [(if horizon>=7 then atom 0 else B.f);(if horizon>=1 then atom 4 else B.f)]})} in
    let distances=R.distances ~report ~internal ~exits:[arc] () in
    List.iter (fun color ->
      List.iter (fun (state,expected) ->
        assert (R.distance distances color (fun (bit,_) -> state land (1 lsl bit)<>0)=expected))
        [0,Some 0;1,Some 1;2,Some 2;3,Some 8;4,Some 4;5,Some 8;6,None;7,None;8,Some 10;9,Some 2]) [E.White;E.Black]
end
module Distances_plain=Distances(Robdds.Plain.Make)
module Distances_c68=Distances(Robdds.C68.Make)
let ()=Distances_plain.run ();Distances_c68.run ()
