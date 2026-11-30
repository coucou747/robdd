(** Finale roi, fou et cavalier blancs contre roi noir. *)
type turn = White | Black
type position = { white_king : int; black_king : int; knight : int option; bishop : int option; turn : turn }
type outcome = Mate_in of int | Draw | Unknown
type move = { piece : string; from_square : int; to_square : int; capture : string option; position : position }

let default_strategy=Robdds.Quotient.Uncanonicalized
module Var_with_copies(Copies:sig val copies:int end) = struct
  type t = int * int
  (* Les deux captures sont placées en tête, puis les bits homologues des
     quatre pièces sont entrelacés. Les deux copies suivent chaque bit. *)
  let rank bit =
    if bit = 18 then 0 else if bit = 25 then 1
    else if bit < 6 then 2 + 4*bit
    else if bit < 12 then 3 + 4*(bit-6)
    else if bit < 18 then 4 + 4*(bit-12)
    else 5 + 4*(bit-19)
  let compare (a,ab) (b,bb) = Stdlib.compare (rank a,ab) (rank b,bb)
  let equal = (=)
  let pp fmt (bit, board) = Format.fprintf fmt "%d:%d" bit board
  let index (bit, board) =
    if bit < 0 || bit >= 26 || board < 0 || board >= Copies.copies then invalid_arg "variable roi-fou-cavalier";
    Copies.copies*26-1 - Copies.copies*(rank bit) - board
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
  let any = function [] -> f | xs -> disj xs
  let vars board = List.init 26 (fun bit -> bit,board)
  let field board start = List.init 6 (fun bit -> start+bit,board)
  let at board start square = Fields.value (field board start) square
  let eq_field_at source target start = Fields.equal (field source start) (field target start)
  let captured board cap = asserttrue (cap,board)
  let present board cap = not' (captured board cap)
  let active board = present board 18 &&& present board 25
  module Encoding_at(P:sig val current:int val next:int end) = struct
    type bdd = B.t
    type var = B.var
    let board_index = function Endgames.Current -> P.current | Endgames.Next -> P.next
    let variables board = vars (board_index board)
    let squares = List.init 64 (fun s -> s mod 8, s / 8)
    let square (x,y) = x + 8*y
    let offsets = [|0;6;12;19|]
    let positions = Array.init O.copies (fun board ->
      Array.map (fun offset -> Array.init 64 (at board offset)) offsets)
    let knights = Array.init O.copies (fun board -> Array.init 64 (fun sq ->
      present board 18 &&& positions.(board).(2).(sq)))
    let bishops = Array.init O.copies (fun board -> Array.init 64 (fun sq ->
      present board 25 &&& positions.(board).(3).(sq)))
    let at board color piece sq =
      let board = board_index board and sq = square sq in
      match color,piece with
      | Endgames.White,Endgames.King -> positions.(board).(0).(sq)
      | Endgames.Black,Endgames.King -> positions.(board).(1).(sq)
      | Endgames.White,Endgames.Knight -> knights.(board).(sq)
      | Endgames.White,Endgames.Bishop -> bishops.(board).(sq)
      | _ -> f
    let occupancy = Array.init O.copies (fun board -> Array.init 64 (fun sq ->
      any [positions.(board).(0).(sq); positions.(board).(1).(sq); knights.(board).(sq); bishops.(board).(sq)]))
    let occupied board sq = occupancy.(board_index board).(square sq)
    let same_knight=eq_field_at P.current P.next 12 &&& equal_var (18,P.current) (18,P.next)
    let same_bishop=eq_field_at P.current P.next 19 &&& equal_var (25,P.current) (25,P.next)
    let wk_same = eq_field_at P.current P.next 0 and bk_same = eq_field_at P.current P.next 6
    let frame color piece = match color,piece with
      | Endgames.White,Endgames.King -> bk_same &&& same_knight &&& same_bishop
      | Endgames.White,Endgames.Knight -> wk_same &&& bk_same &&& same_bishop &&& equal_var (18,P.current) (18,P.next)
      | Endgames.White,Endgames.Bishop -> wk_same &&& bk_same &&& same_knight &&& equal_var (25,P.current) (25,P.next)
      | Endgames.Black,Endgames.King -> wk_same
      | _ -> f
    let move color piece _ dest promotion =
      if promotion <> None then f else
      let dest = square dest in
      match color,piece with
      | Endgames.White,Endgames.King -> positions.(P.next).(0).(dest)
      | Endgames.White,Endgames.Knight -> positions.(P.next).(2).(dest)
      | Endgames.White,Endgames.Bishop -> positions.(P.next).(3).(dest)
      | Endgames.Black,Endgames.King ->
          let takes_n = knights.(P.current).(dest) and takes_b = bishops.(P.current).(dest) in
          let updates = any [
            not' takes_n &&& not' takes_b &&& same_knight &&& same_bishop;
            takes_n &&& captured P.next 18 &&& positions.(P.next).(2).(0) &&& same_bishop;
            takes_b &&& captured P.next 25 &&& positions.(P.next).(3).(0) &&& same_knight] in
          positions.(P.next).(1).(dest) &&& updates
      | _ -> f
    let en_passant_right _ _ = f
    let en_passant _ _ _ = f
    let castle_right _ _ = f
    let castle _ _ _ = f
    let pawn_start_rank = function Endgames.White -> 1 | Endgames.Black -> 6
    let promotion_rank = function Endgames.White -> 7 | Endgames.Black -> 0
  end
  module Encoding=Encoding_at(struct let current=0 let next=1 end)
  module Rules = Endgames.Make(B)(Encoding)
  let valid_raw board =
    let state = if board = 0 then Endgames.Current else Endgames.Next in
    let p = Encoding.positions.(board) and n = Encoding.knights.(board) and b = Encoding.bishops.(board) in
    let no_overlap = all (List.init 64 (fun sq ->
      let wk = p.(0).(sq) and bk = p.(1).(sq) in
      not' ((wk &&& bk) ||| (n.(sq) &&& (wk ||| bk ||| b.(sq))) ||| (b.(sq) &&& (wk ||| bk))))) in
    let canonical = (present board 18 ||| at board 12 0) &&& (present board 25 ||| at board 19 0) in
    let coherent = no_overlap &&& canonical &&& Rules.safe state Endgames.White in
    let check = not' (Rules.safe state Endgames.Black) in
    coherent &&& not' check, coherent, check
  let valid_cache = [|lazy (valid_raw 0); lazy (valid_raw 1)|]
  let valid board turn =
    if board < 0 || board > 1 then invalid_arg "état roi-fou-cavalier";
    let white, black, check = Lazy.force valid_cache.(board) in
    (if turn = White then white else black),check
  let material_positions () =
    let white,_ = valid 0 White and black,_ = valid 0 Black in
    count (vars 0) (white &&& active 0), count (vars 0) (black &&& active 0)
  (* Pour les préimages du point fixe, les contraintes de validité sont
     appliquées aux ensembles source et cible, ce qui évite de les dupliquer
     dans chaque relation. [transition_piece] reste la relation légale publique. *)
  let raw_transition_piece turn piece =
    let color = if turn = White then Endgames.White else Endgames.Black in
    Rules.transition ~source:(active 0) ~pieces:[piece] color
  let raw_transitions turn =
    let pieces = if turn = White then [Endgames.King; Endgames.Knight; Endgames.Bishop] else [Endgames.King] in
    List.map (raw_transition_piece turn) pieces
  let transition_piece turn piece =
    let color = if turn = White then Endgames.White else Endgames.Black in
    let current,_ = valid 0 turn and next,_ = valid 1 (if turn = White then Black else White) in
    Rules.transition ~source:(active 0 &&& current) ~target:next ~pieces:[piece] color
  let transitions turn =
    let pieces = if turn = White then [Endgames.King; Endgames.Knight; Endgames.Bishop] else [Endgames.King] in
    List.map (transition_piece turn) pieces
  let transition turn = any (transitions turn)
  let assign p (bit,board) =
    if board <> 0 then invalid_arg "état suivant";
    let value, offset =
      if bit < 6 then p.white_king,0
      else if bit < 12 then p.black_king,6
      else if bit < 18 then Option.value p.knight ~default:0,12
      else if bit = 18 then (if p.knight = None then 1 else 0),18
      else if bit < 25 then Option.value p.bishop ~default:0,19
      else (if p.bishop = None then 1 else 0),25 in
    Fields.bit value (bit-offset)
  let is_valid p =
    let inside s = s >= 0 && s < 64 in
    inside p.white_king && inside p.black_king &&
    Option.fold ~none:true ~some:inside p.knight && Option.fold ~none:true ~some:inside p.bishop &&
    let states,_ = valid 0 p.turn in fetch (assign p) states
  let color = function White -> Endgames.White | Black -> Endgames.Black
  let turn = function Endgames.White -> White | Endgames.Black -> Black
  module Game = struct
    type bdd = B.t
    type var = B.var
    type nonrec position = position
    type nonrec move = move
    let variables = Encoding.variables
    let black_in_check = snd (valid 0 Black)
    let valid side = fst (valid 0 (turn side))
    let active = active 0
    let relations side = raw_transitions (turn side)
    let is_valid = is_valid
    let turn p = color p.turn
    let assignment = assign
    let decode side bindings =
      let get = Fields.bindings bindings in
      let value offset = Fields.decode get (field 0 offset) in
      {white_king=value 0; black_king=value 6;
       knight=(if get (18,0) then None else Some (value 12));
       bishop=(if get (25,0) then None else Some (value 19));
       turn=(if side = Endgames.White then White else Black)}
    let move p next =
      let piece, from_square, to_square =
        if p.turn = Black then "Roi noir", p.black_king, next.black_king
        else if p.white_king <> next.white_king then "Roi blanc", p.white_king, next.white_king
        else if p.knight <> next.knight then "Cavalier blanc", Option.get p.knight, Option.get next.knight
        else "Fou blanc", Option.get p.bishop, Option.get next.bishop in
      let capture = if p.knight <> None && next.knight = None then Some "Cavalier blanc"
        else if p.bishop <> None && next.bishop = None then Some "Fou blanc" else None in
      {piece; from_square; to_square; capture; position=next}
    let destination m = m.position
    let compare_moves a b =
      let rank = function "Roi blanc" | "Roi noir" -> 0 | "Cavalier blanc" -> 1 | _ -> 2 in
      compare (rank a.piece, a.from_square, a.to_square) (rank b.piece, b.from_square, b.to_square)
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
  let before = Common.before
  type layer_count = { turn : turn; plies : int; positions : int }
  type report = Common.report
  let build ?max_plies ?on_layer () =
    let on_layer = Option.map (fun callback (layer : Endgames.layer_count) ->
      callback {turn=turn layer.turn; plies=layer.plies; positions=layer.positions}) on_layer in
    Common.build ?quotient:(quotient_options ()) ?max_plies ?on_layer ()
  let complete = Common.complete
  let outcome r p = match Common.outcome r p with
    | Endgames.Mate_in n -> Mate_in n | Endgames.Draw -> Draw | Endgames.Unknown -> Unknown
  let layer_counts r = List.map (fun (layer : Endgames.layer_count) ->
    {turn=turn layer.turn; plies=layer.plies; positions=layer.positions}) (Common.layer_counts r)
  let canonical_exact_mates r side plies=Common.canonical_exact_mates r (color side) plies
  let exact_mates r side plies = Common.exact_mates r (color side) plies
  let draws r side = Common.draws r (color side)
  let known_draws r side = Common.known_draws r (color side)
  let iter_positions side fn states = Common.iter_positions (color side) fn states
  let totals ?(present_only=false) r = Common.totals ~active_only:present_only r
  let moves = Common.moves
  let best_moves = Common.best_moves
  let principal_variation = Common.principal_variation
end

module Make(B:Robdds.Intf.S with type var=Var.t)=Make_with_options(B)(struct
  let strategy=default_strategy let copies=Robdds.Quotient.copies strategy end)
