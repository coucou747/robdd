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
  let rights = ref true
  let frame_enabled = ref true
  let truth b = if b then B.t else B.f
  module E = struct
    type bdd = B.t
    type var = B.var
    let variables = function Current -> [0] | Next -> [1]
    let squares = List.init 8 (fun x -> List.init 8 (fun y -> x,y)) |> List.concat
    let at board c p sq =
      truth (List.mem (c,p,sq) (if board = Current then !current else !next))
    let occupied board sq =
      truth (List.exists (fun (_,_,s) -> s = sq) (if board = Current then !current else !next))
    let frame _ _ = truth !frame_enabled
    let move _ _ a b promotion = truth (!special = "" && (a,b,promotion) = !wanted)
    let en_passant_right _ _ = truth !rights
    let en_passant _ a b = truth (!special = "ep" && (a,b,None) = !wanted)
    let castle_right _ _ = truth !rights
    let castle _ a b = truth (!special = "castle" && (a,b,None) = !wanted)
    let pawn_start_rank = function White -> 1 | Black -> 6
    let promotion_rank = function White -> 7 | Black -> 0
  end
  module G = Chess.Endgames.Make(B)(E)
  let check_color color expected = assert (B.equals (G.transition color) (truth expected))
  let check = check_color White
  let test piece from_ dest extras promotion expected =
    let wk = if piece = King then from_ else 0,0 in
    current := (White,King,wk) :: (Black,King,(3,3)) :: extras @ (if piece = King then [] else [White,piece,from_]);
    next := (White,King,(if piece = King then dest else wk)) :: [Black,King,(3,3)];
    wanted := from_,dest,promotion; special := ""; check expected
  let run () =
    assert (B.equals (G.before (B.equal_var 0 1) (B.asserttrue 0)) (B.asserttrue 0));
    test Knight (1,1) (2,3) [] None true;
    assert (B.equals (G.transition ~pieces:[Knight] White) (G.transition White));
    assert (B.equals (G.transition ~pieces:[King] White) B.f);
    assert (B.equals (G.transition ~source:(B.asserttrue 0) ~target:(B.asserttrue 1) White)
      (B.((&&&) (asserttrue 0) (asserttrue 1))));
    frame_enabled := false; check false; frame_enabled := true;
    test Knight (1,1) (1,3) [] None false;
    test Knight (1,1) (2,3) [White,Bishop,(2,3)] None false;
    test Bishop (1,1) (2,2) [Black,Rook,(2,2)] None true;
    test Rook (1,1) (1,3) [] None true;
    test Rook (1,3) (3,3) [] None false;
    test Rook (1,1) (1,3) [White,Bishop,(1,2)] None false;
    test Queen (1,1) (3,1) [] None true;
    test King (0,0) (0,1) [] None true;
    test Pawn (1,1) (1,2) [] None true;
    test Pawn (1,1) (1,3) [White,Bishop,(1,2)] (Some Queen) false;
    test Pawn (1,6) (1,7) [] (Some Knight) true;
    test Pawn (1,6) (1,7) [] (Some Queen) true;
    test Pawn (1,6) (1,7) [] None false;
    test Pawn (1,1) (2,2) [Black,Rook,(2,2)] None true;
    current := [White,King,(4,0); White,Rook,(4,1); Black,King,(0,7); Black,Rook,(4,7)];
    next := [White,King,(4,0); White,Rook,(5,1); Black,King,(0,7); Black,Rook,(4,7)];
    wanted := (4,1),(5,1),None; special := ""; check false;
    next := [White,King,(4,0); White,Rook,(4,2); Black,King,(0,7); Black,Rook,(4,7)];
    wanted := (4,1),(4,2),None; check true;
    current := [White,King,(0,0); Black,King,(7,7); Black,Pawn,(1,1)];
    next := [White,King,(0,0); Black,King,(7,7); Black,Knight,(1,0)];
    wanted := (1,1),(1,0),Some Knight; check_color Black true;
    current := [White,King,(0,0); Black,King,(7,7); White,Pawn,(4,4); Black,Pawn,(5,4)];
    next := [White,King,(0,0); Black,King,(7,7); White,Pawn,(5,5)];
    wanted := (4,4),(5,5),None; special := "ep"; rights := true; check true;
    rights := false; check false; rights := true;
    current := [White,King,(0,0); Black,King,(7,7); White,Pawn,(4,4)]; check false;
    current := [White,King,(0,0); Black,King,(7,7); White,Pawn,(4,3); Black,Pawn,(5,3)];
    wanted := (4,3),(5,4),None; check false;
    current := [White,King,(0,0); Black,King,(7,7); Black,Pawn,(3,3); White,Pawn,(4,3)];
    next := [White,King,(0,0); Black,King,(7,7); Black,Pawn,(4,2)];
    wanted := (3,3),(4,2),None; check_color Black true;
    current := [White,King,(4,0); Black,King,(4,7); White,Rook,(7,0)];
    next := [White,King,(6,0); Black,King,(4,7); White,Rook,(5,0)];
    wanted := (4,0),(6,0),None; special := "castle"; check true;
    assert (B.equals (G.transition ~pieces:[Rook] White) B.f);
    rights := false; check false; rights := true;
    current := [White,King,(4,0); Black,King,(4,7)]; check false;
    current := [White,King,(4,0); Black,King,(4,7); White,Rook,(7,0); Black,Rook,(5,7)]; check false;
    current := [White,King,(4,0); Black,King,(4,7); White,Rook,(0,0); White,Knight,(1,0)];
    next := [White,King,(2,0); Black,King,(4,7); White,Rook,(3,0)];
    wanted := (4,0),(2,0),None; check false;
    current := [White,King,(4,0); Black,King,(4,7); White,Rook,(0,0)]; check true;
    current := [White,King,(4,0); Black,King,(4,7); Black,Rook,(0,7)];
    next := [White,King,(4,0); Black,King,(2,7); Black,Rook,(3,7)];
    wanted := (4,7),(2,7),None; check_color Black true

end
module Plain = Test(Robdds.Plain.Make)
module C68 = Test(Robdds.C68.Make)
let () = Plain.run (); C68.run ()
