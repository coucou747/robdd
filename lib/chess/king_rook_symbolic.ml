(** Variables alternées entre état courant et suivant, pour garder compactes
    les égalités entre les deux copies. *)
(* Qualified independently: bench/canonical-specialized.json. *)
let default_strategy=Robdds.Quotient.Transition
module Var_with_copies(Copies:sig val copies:int end) = struct
  type t = int * int
  let compare = Stdlib.compare
  let equal = (=)
  let pp f (bit,board) = Format.fprintf f "%d:%d" bit board
  let index (bit,board) =
    if bit < 0 || bit >= 19 || board < 0 || board >= Copies.copies then invalid_arg "variable roi-tour";
    Copies.copies*19-1 - (Copies.copies*bit+board)
end

module Var=Var_with_copies(struct let copies=Robdds.Quotient.copies default_strategy end)
module Make_with_options (B : Robdds.Intf.S with type var = int*int)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int end) = struct
  let () = if (O.copies<>2 && O.copies<>3) ||
    (O.strategy<>Robdds.Quotient.Uncanonicalized && O.copies<>3) then
    invalid_arg "La canonisation nécessite trois copies (sinon deux ou trois)"

  open B
  module Fields = Binary_fields.Make(B)
  let all = function [] -> t | xs -> conj xs
  let field board start = List.init 6 (fun bit -> start+bit,board)
  let at board start square = Fields.value (field board start) square
  let eq_field_at source target start = Fields.equal (field source start) (field target start)
  let captured board = asserttrue (18,board)
  let present board = not' (captured board)
  let on board piece = Array.init 64 (at board piece)
  let vars board = List.init 19 (fun bit -> bit,board)
  module Encoding_at(P:sig val current:int val next:int end) = struct
    type bdd = B.t
    type var = B.var
    let board_index = function Endgames.Current -> P.current | Endgames.Next -> P.next
    let variables board = vars (board_index board)
    let squares = List.init 64 (fun s -> s mod 8, s / 8)
    let square (x,y) = x + 8*y
    (* Les tableaux évitent de reconstruire les tests de case à chaque règle. *)
    let positions = Array.init O.copies (fun board ->
      Array.init 3 (fun piece -> on board (piece * 6)))
    let rooks = Array.init O.copies (fun board ->
      Array.init 64 (fun sq -> present board &&& positions.(board).(2).(sq)))
    let at board color piece sq =
      let board = board_index board and sq = square sq in
      match color, piece with
      | Endgames.White, Endgames.King -> positions.(board).(0).(sq)
      | Endgames.Black, Endgames.King -> positions.(board).(1).(sq)
      | Endgames.White, Endgames.Rook -> rooks.(board).(sq)
      | _ -> f
    let occupancy = Array.init O.copies (fun board -> Array.init 64 (fun sq ->
      positions.(board).(0).(sq) ||| positions.(board).(1).(sq) ||| rooks.(board).(sq)))
    let occupied board sq = occupancy.(board_index board).(square sq)
    let same_wk = eq_field_at P.current P.next 0 and same_bk = eq_field_at P.current P.next 6 and same_rook = eq_field_at P.current P.next 12
    let same_capture = equal_var (18,P.current) (18,P.next)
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
          positions.(P.next).(0).(dest)
      | Endgames.White, Endgames.Rook ->
          positions.(P.next).(2).(dest)
      | Endgames.Black, Endgames.King ->
          let rook_captured = present P.current &&& positions.(P.current).(2).(dest) in
          positions.(P.next).(1).(dest) &&&
          ((not' rook_captured &&& same_rook &&& same_capture) |||
           (rook_captured &&& captured P.next &&& positions.(P.next).(2).(0)))
      | _ -> f
    let en_passant_right _ _ = f
    let en_passant _ _ _ = f
    let castle_right _ _ = f
    let castle _ _ _ = f
    let pawn_start_rank = function Endgames.White -> 1 | Endgames.Black -> 6
    let promotion_rank = function Endgames.White -> 7 | Endgames.Black -> 0
  end
  module Encoding=Encoding_at(struct let current=0 let next=1 end)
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
  let assignment p (bit,board) =
    if board <> 0 then invalid_arg "état suivant";
    let value = if bit < 6 then p.King_rook.white_king else if bit < 12 then p.black_king
      else if bit < 18 then Option.value p.rook ~default:0 else if p.rook = None then 1 else 0 in
    if bit = 18 then value = 1 else Fields.bit value (bit mod 6)
  let is_valid p =
    let inside sq = sq >= 0 && sq < 64 in
    inside p.King_rook.white_king && inside p.black_king &&
    (match p.rook with None -> true | Some sq -> inside sq) &&
    let states, _ = valid 0 p.turn in
    fetch (assignment p) states
  module Game = struct
    type bdd = B.t
    type var = B.var
    type position = King_rook.position
    type move = King_rook.move
    let variables = Encoding.variables
    let black_in_check = snd (valid 0 King_rook.Black)
    let valid color = fst (valid 0 (if color = Endgames.White then King_rook.White else King_rook.Black))
    let active = present 0
    let relations color = [transition (if color = Endgames.White then King_rook.White else King_rook.Black)]
    let is_valid = is_valid
    let turn p = if p.King_rook.turn = King_rook.White then Endgames.White else Endgames.Black
    let assignment = assignment
    let decode turn bindings =
      let get = Fields.bindings bindings in
      let value offset = Fields.decode get (field 0 offset) in
      King_rook.{white_king=value 0; black_king=value 6;
        rook=(if get (18,0) then None else Some (value 12));
        turn=(if turn = Endgames.White then White else Black)}
    let move p next =
      let piece, from_square, to_square =
        if p.King_rook.turn = King_rook.Black then "Roi noir", p.black_king, next.King_rook.black_king
        else if p.white_king <> next.white_king then "Roi blanc", p.white_king, next.white_king
        else "Tour blanche", Option.get p.rook, Option.get next.rook in
      King_rook.{piece; from_square; to_square;
        capture=(p.rook <> None && next.rook = None); position=next}
    let destination m = m.King_rook.position
    let compare_moves a b =
      let rank piece = if piece = "Tour blanche" then 1 else 0 in
      compare (rank a.King_rook.piece, a.from_square, a.to_square)
              (rank b.King_rook.piece, b.from_square, b.to_square)
    let equal_positions = (=)
  end
  module Y=Symetries.Make(B)(Encoding)
  module Q=Robdds.Quotient.Make(B)
  let quotient=lazy (
    let module InternalEncoding=Encoding_at(struct let current=2 let next=1 end) in
    let module InternalRules=Endgames.Make(B)(InternalEncoding) in
    let _,context=Y.create ~variables:vars ~domain:(Game.valid Endgames.White ||| Game.valid Endgames.Black) in
    let arcs=Array.init 2 (fun i->let side=if i=0 then Endgames.White else Endgames.Black in
      Q.arc O.strategy ~source:context ~target:context ~relation:(lazy (
        InternalRules.transition ~source:(Q.rename vars 0 2 (Game.valid side &&& Game.active))
          ~target:(Game.valid (if side=Endgames.White then Endgames.Black else Endgames.White)
                   |> Q.rename vars 0 1) side))) in
    context,arcs)
  module Common = Endgames.Solver(B)(Game)
  let quotient_options () = if O.strategy=Robdds.Quotient.Uncanonicalized then None else
    let context,arcs=Lazy.force quotient in
    Some Common.{domain=Q.canonical context;expand=Q.expand context;
      preimage=(fun color states->arcs.(if color=Endgames.White then 0 else 1).before states)}
  type result_counts = { winning : int; drawn : int }
  type counts = { white : result_counts; black : result_counts }
  type table = Common.report
  let before = Common.before
  let build () = Common.build ?quotient:(quotient_options ()) ()
  let convert_counts (ww,wd,bw,bd) =
    {white={winning=ww; drawn=Option.get wd}; black={winning=bw; drawn=Option.get bd}}
  let canonical_counts table = convert_counts (Common.canonical_totals table)
  let counts table = convert_counts (Common.totals table)
  let count_only () = convert_counts (Common.count_only ?quotient:(quotient_options ()) ())
  let outcome table p = match Common.outcome table p with
    | Endgames.Mate_in n -> King_rook.Mate_in n
    | Endgames.Draw -> King_rook.Draw
    | Endgames.Unknown -> failwith "Classement complet attendu"
  let moves = Common.moves
  let best_moves table p = Option.get (Common.best_moves table p)
  let principal_variation table p = Option.get (Common.principal_variation table p)
end

module Make(B:Robdds.Intf.S with type var=Var.t)=Make_with_options(B)(struct
  let strategy=default_strategy let copies=Robdds.Quotient.copies strategy end)
