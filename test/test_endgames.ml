module type Factory = functor (V : Robdds.Intf.IndexedVariable) -> Robdds.Intf.S with type var = V.t
module Var = struct
  type t = int
  let compare = Int.compare
  let equal = Int.equal
  let pp = Format.pp_print_int
  let index x = 10-x
end
module Test (F : Factory) = struct
  module B = F(Var)
  open Chess.Endgames
  let current = ref [] and next = ref []
  let wanted = ref ((0,0),(0,0),None)
  let special = ref ""
  let truth b = if b then B.t else B.f
  module E = struct
    type bdd = B.t
    type var = B.var
    let variables = function Current -> [0] | Next -> [1]
    let squares = List.init 4 (fun x -> List.init 4 (fun y -> x,y)) |> List.concat
    let at board c p sq =
      truth (List.mem (c,p,sq) (if board = Current then !current else !next))
    let occupied board sq =
      truth (List.exists (fun (_,_,s) -> s = sq) (if board = Current then !current else !next))
    let move _ _ a b promotion = truth (!special = "" && (a,b,promotion) = !wanted)
    let en_passant _ a b = truth (!special = "ep" && (a,b,None) = !wanted)
    let castle _ a b = truth (!special = "castle" && (a,b,None) = !wanted)
    let pawn_start_rank = function White -> 1 | Black -> 2
    let promotion_rank = function White -> 3 | Black -> 0
  end
  module G = Chess.Endgames.Make(B)(E)
  let check expected = assert (B.equals (G.transition White) (truth expected))
  let test piece from_ dest extras promotion expected =
    let wk = if piece = King then from_ else 0,0 in
    current := (White,King,wk) :: (Black,King,(3,3)) :: extras @ (if piece = King then [] else [White,piece,from_]);
    next := (White,King,(if piece = King then dest else wk)) :: [Black,King,(3,3)];
    wanted := from_,dest,promotion; special := ""; check expected
  let run () =
    assert (B.equals (G.before (B.equal_var 0 1) (B.asserttrue 0)) (B.asserttrue 0));
    test Knight (1,1) (2,3) [] None true;
    test Knight (1,1) (1,3) [] None false;
    test Bishop (1,1) (2,2) [Black,Rook,(2,2)] None true;
    test Rook (1,1) (1,3) [] None true;
    test Rook (1,1) (1,3) [White,Bishop,(1,2)] None false;
    test Queen (1,1) (3,1) [] None true;
    test King (0,0) (0,1) [] None true;
    test Pawn (1,1) (1,2) [] None true;
    test Pawn (1,1) (1,3) [White,Bishop,(1,2)] (Some Queen) false;
    test Pawn (1,2) (1,3) [] (Some Knight) true;
    test Pawn (1,1) (2,2) [Black,Rook,(2,2)] None true;
    current := [White,King,(0,0); Black,King,(3,3); White,Pawn,(1,1); Black,Pawn,(2,1)];
    next := [White,King,(0,0); Black,King,(3,3); White,Pawn,(2,2)];
    wanted := (1,1),(2,2),None; special := "ep"; check true;
    current := [White,King,(0,0); Black,King,(3,3); White,Rook,(3,0)];
    next := [White,King,(2,0); Black,King,(3,3); White,Rook,(1,0)];
    wanted := (0,0),(2,0),None; special := "castle"; check true;
    current := (Black,Rook,(1,3)) :: !current; check false
end
module Plain = Test(Robdds.Plain.Make)
module C68 = Test(Robdds.C68.Make)
let () = Plain.run (); C68.run ()
