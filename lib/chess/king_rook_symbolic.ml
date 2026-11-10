(** Variables alternées entre état courant et suivant, pour garder compactes
    les égalités entre les deux copies. *)
module Var = struct
  type t = int * int
  let compare = Stdlib.compare
  let equal = (=)
  let pp f (bit,board) = Format.fprintf f "%d:%d" bit board
  let index (bit,board) =
    if bit < 0 || bit >= 19 || board < 0 || board > 1 then invalid_arg "variable roi-tour";
    37 - (2*bit+board)
end

module Make (B : Robdds.Intf.S with type var = Var.t) = struct
  open B
  let all = function [] -> t | xs -> conj xs
  let at board start square =
    all (List.init 6 (fun bit -> assertvar (start+bit,board) (square land (1 lsl bit) <> 0)))
  let eq_field start = all (List.init 6 (fun bit -> equal_var (start+bit,0) (start+bit,1)))
  let captured board = asserttrue (18,board)
  let present board = not' (captured board)
  let on board piece = Array.init 64 (at board piece)
  let vars board = List.init 19 (fun bit -> bit,board)
  module Encoding = struct
    type bdd = B.t
    type var = B.var
    let board_index = function Endgames.Current -> 0 | Endgames.Next -> 1
    let variables board = vars (board_index board)
    let squares = List.init 64 (fun s -> s mod 8, s / 8)
    let square (x,y) = x + 8*y
    (* Les tableaux évitent de reconstruire les tests de case à chaque règle. *)
    let positions = Array.init 2 (fun board ->
      Array.init 3 (fun piece -> on board (piece * 6)))
    let rooks = Array.init 2 (fun board ->
      Array.init 64 (fun sq -> present board &&& positions.(board).(2).(sq)))
    let at board color piece sq =
      let board = board_index board and sq = square sq in
      match color, piece with
      | Endgames.White, Endgames.King -> positions.(board).(0).(sq)
      | Endgames.Black, Endgames.King -> positions.(board).(1).(sq)
      | Endgames.White, Endgames.Rook -> rooks.(board).(sq)
      | _ -> f
    let occupancy = Array.init 2 (fun board -> Array.init 64 (fun sq ->
      positions.(board).(0).(sq) ||| positions.(board).(1).(sq) ||| rooks.(board).(sq)))
    let occupied board sq = occupancy.(board_index board).(square sq)
    let same_wk = eq_field 0 and same_bk = eq_field 6 and same_rook = eq_field 12
    let same_capture = equal_var (18,0) (18,1)
    (* Seulement les changements d'encodage : déplacements, obstacles,
       captures amies et sécurité sont déterminés par Endgames.Make. *)
    let frame color piece = match color, piece with
      | Endgames.White, Endgames.King -> same_bk &&& same_rook &&& same_capture
      | Endgames.White, Endgames.Rook -> same_wk &&& same_bk &&& same_capture
      | Endgames.Black, Endgames.King -> same_wk
      | _ -> f
    let move color piece _ dest promotion =
      if promotion <> None then f else
      let dest = square dest in
      match color, piece with
      | Endgames.White, Endgames.King ->
          positions.(1).(0).(dest)
      | Endgames.White, Endgames.Rook ->
          positions.(1).(2).(dest)
      | Endgames.Black, Endgames.King ->
          let rook_captured = present 0 &&& positions.(0).(2).(dest) in
          positions.(1).(1).(dest) &&&
          ((not' rook_captured &&& same_rook &&& same_capture) |||
           (rook_captured &&& captured 1 &&& positions.(1).(2).(0)))
      | _ -> f
    let en_passant_right _ _ = f
    let en_passant _ _ _ = f
    let castle_right _ _ = f
    let castle _ _ _ = f
    let pawn_start_rank = function Endgames.White -> 1 | Endgames.Black -> 6
    let promotion_rank = function Endgames.White -> 7 | Endgames.Black -> 0
  end
  module Rules = Endgames.Make (B) (Encoding)
  let compute_valid board =
    let wk = on board 0 and bk = on board 6 and rook = on board 12 in
    let state = if board = 0 then Endgames.Current else Endgames.Next in
    let kings_distinct = all (List.init 64 (fun sq -> not' (wk.(sq) &&& bk.(sq)))) in
    let separated = kings_distinct &&& Rules.safe state Endgames.White in
    let no_overlap = all (List.init 64 (fun a -> not' (rook.(a) &&& (wk.(a) ||| bk.(a))))) in
    let canonical = at board 12 0 in
    let legal = separated &&& ((captured board &&& canonical) ||| (present board &&& no_overlap)) in
    let checks = not' (Rules.safe state Endgames.Black) in
    legal, checks
  let cache_valid board = lazy (
    let black_valid, checks = compute_valid board in
    let white_valid = black_valid &&& not' checks in
    white_valid, black_valid, checks)
  let valid_cache = [| cache_valid 0; cache_valid 1 |]
  let valid board turn =
    if board < 0 || board > 1 then invalid_arg "état roi-tour";
    let white_valid, black_valid, checks = Lazy.force valid_cache.(board) in
    (if turn = King_rook.White then white_valid else black_valid), checks
  let transition turn =
    let color = if turn = King_rook.White then Endgames.White else Endgames.Black in
    let current,_ = valid 0 turn in
    let following,_ = valid 1 (if turn = King_rook.White then King_rook.Black else King_rook.White) in
    Rules.transition ~source:(present 0 &&& current) ~target:following color
  let vars_next = VarsSet.from_list (vars 1)
  let to_next = VarsMap.from_list (List.init 19 (fun bit -> (bit,0),(bit,1)))
  let before relation target =
    remove_variables vars_next (relation &&& rename_variables to_next target)
  type result_counts = { winning : int; drawn : int }
  type counts = { white : result_counts; black : result_counts }
  type table = { white : B.t list; black : B.t list; counts : counts;
                 white_transition : B.t; black_transition : B.t }
  let count_results valid winning =
    let winning_count = count (vars 0) winning in
    { winning = winning_count; drawn = count (vars 0) valid - winning_count }
  (* Les ensembles cumulés sont conservés uniquement pour les distances. *)
  let solve ~keep_layers () =
    let vw,_ = valid 0 King_rook.White and vb,check = valid 0 King_rook.Black in
    let tw = transition King_rook.White and tb = transition King_rook.Black in
    let has_black = before tb t in
    let initial = vb &&& check &&& not' has_black in
    let rec loop white black whites blacks =
      let white' = white ||| (vw &&& before tw black) in
      let black' = black ||| (vb &&& has_black &&& not' (before tb (not' white'))) in
      if equals white white' && equals black black' then
        let counts = {white = count_results vw white; black = count_results vb black} in
        counts, List.rev whites, List.rev blacks, tw, tb
      else if keep_layers then loop white' black' (white'::whites) (black'::blacks)
      else loop white' black' [] []
    in loop f initial (if keep_layers then [f] else []) (if keep_layers then [initial] else [])
  let build () =
    let counts, white, black, white_transition, black_transition = solve ~keep_layers:true () in
    {white; black; counts; white_transition; black_transition}
  let counts table = table.counts
  let count_only () = let counts, _, _, _, _ = solve ~keep_layers:false () in counts
  let assignment p (bit,board) =
    if board <> 0 then invalid_arg "état suivant";
    let value = if bit < 6 then p.King_rook.white_king else if bit < 12 then p.black_king
      else if bit < 18 then Option.value p.rook ~default:0 else if p.rook = None then 1 else 0 in
    if bit = 18 then value = 1 else value land (1 lsl (bit mod 6)) <> 0
  let is_valid p =
    let inside sq = sq >= 0 && sq < 64 in
    inside p.King_rook.white_king && inside p.black_king &&
    (match p.rook with None -> true | Some sq -> inside sq) &&
    let states, _ = valid 0 p.turn in
    fetch (assignment p) states
  let outcome table p =
    if not (is_valid p) then invalid_arg "Position illégale";
    let layers = match p.turn with King_rook.White -> table.white | King_rook.Black -> table.black in
    let rec find i = function
      | [] -> King_rook.Draw
      | layer::rest -> if fetch (assignment p) layer then
          King_rook.Mate_in (if p.turn = King_rook.White then 2*i-1 else 2*i)
        else find (i+1) rest in
    find 0 layers

  let moves table p =
    if not (is_valid p) then invalid_arg "Position illégale";
    let relation = if p.turn = King_rook.White then table.white_transition else table.black_transition in
    let state = all (List.map (fun var -> assertvar var (assignment p var)) (vars 0)) in
    let successor = remove_variables (VarsSet.from_list (vars 0)) (state &&& relation) in
    let to_current = VarsMap.from_list (List.init 19 (fun bit -> (bit,1),(bit,0))) in
    let successor = rename_variables to_current successor in
    let result = ref [] in
    iter (fun bindings ->
      let bits = Array.make 19 false in
      List.iter (fun ((bit,_), value) -> bits.(bit) <- value) bindings;
      let value offset =
        let result = ref 0 in
        for bit = 0 to 5 do if bits.(offset+bit) then result := !result lor (1 lsl bit) done;
        !result in
      let next = King_rook.{white_king=value 0; black_king=value 6;
        rook=(if bits.(18) then None else Some (value 12));
        turn=(if p.turn = White then Black else White)} in
      let piece, from_square, to_square =
        if p.turn = King_rook.Black then "Roi noir", p.black_king, next.black_king
        else if p.white_king <> next.white_king then "Roi blanc", p.white_king, next.white_king
        else "Tour blanche", Option.get p.rook, Option.get next.rook in
      result := King_rook.{piece; from_square; to_square;
        capture=(p.rook <> None && next.rook = None); position=next} :: !result
    ) (vars 0) successor;
    List.sort (fun a b ->
      let rank piece = if piece = "Tour blanche" then 1 else 0 in
      compare (rank a.King_rook.piece, a.from_square, a.to_square)
              (rank b.King_rook.piece, b.from_square, b.to_square)) !result

  let best_moves table p =
    let candidates = moves table p in
    match outcome table p with
    | King_rook.Mate_in 0 -> []
    | King_rook.Mate_in n -> List.filter (fun m -> outcome table m.King_rook.position = King_rook.Mate_in (n-1)) candidates
    | King_rook.Draw -> List.filter (fun m -> outcome table m.King_rook.position = King_rook.Draw) candidates
  let principal_variation table p =
    let rec loop visited p acc =
      if List.mem p visited then List.rev acc, true else
      match best_moves table p with
      | [] -> List.rev acc, false
      | m::_ -> loop (p::visited) m.King_rook.position (m::acc)
    in loop [] p []
end
