(** Finale roi, fou et cavalier blancs contre roi noir. *)
type turn = White | Black
type position = { white_king : int; black_king : int; knight : int option; bishop : int option; turn : turn }
type outcome = Mate_in of int | Draw | Unknown

module Var = struct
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
    if bit < 0 || bit >= 26 || board < 0 || board > 1 then invalid_arg "variable roi-fou-cavalier";
    51 - 2*(rank bit) - board
end

module Make (B : Robdds.Intf.S with type var = Var.t) = struct
  open B
  let all = function [] -> t | xs -> conj xs
  let any = function [] -> f | xs -> disj xs
  let vars board = List.init 26 (fun bit -> bit,board)
  let at board start square =
    all (List.init 6 (fun bit -> assertvar (start+bit,board) (square land (1 lsl bit) <> 0)))
  let eq_field start = all (List.init 6 (fun bit -> equal_var (start+bit,0) (start+bit,1)))
  let captured board cap = asserttrue (cap,board)
  let present board cap = not' (captured board cap)
  let active board = present board 18 &&& present board 25
  let same_knight = eq_field 12 &&& equal_var (18,0) (18,1)
  let same_bishop = eq_field 19 &&& equal_var (25,0) (25,1)
  module Encoding = struct
    type bdd = B.t
    type var = B.var
    let board_index = function Endgames.Current -> 0 | Endgames.Next -> 1
    let variables board = vars (board_index board)
    let squares = List.init 64 (fun s -> s mod 8, s / 8)
    let square (x,y) = x + 8*y
    let offsets = [|0;6;12;19|]
    let positions = Array.init 2 (fun board ->
      Array.map (fun offset -> Array.init 64 (at board offset)) offsets)
    let knights = Array.init 2 (fun board -> Array.init 64 (fun sq ->
      present board 18 &&& positions.(board).(2).(sq)))
    let bishops = Array.init 2 (fun board -> Array.init 64 (fun sq ->
      present board 25 &&& positions.(board).(3).(sq)))
    let at board color piece sq =
      let board = board_index board and sq = square sq in
      match color,piece with
      | Endgames.White,Endgames.King -> positions.(board).(0).(sq)
      | Endgames.Black,Endgames.King -> positions.(board).(1).(sq)
      | Endgames.White,Endgames.Knight -> knights.(board).(sq)
      | Endgames.White,Endgames.Bishop -> bishops.(board).(sq)
      | _ -> f
    let occupancy = Array.init 2 (fun board -> Array.init 64 (fun sq ->
      any [positions.(board).(0).(sq); positions.(board).(1).(sq); knights.(board).(sq); bishops.(board).(sq)]))
    let occupied board sq = occupancy.(board_index board).(square sq)
    let wk_same = eq_field 0 and bk_same = eq_field 6
    let frame color piece = match color,piece with
      | Endgames.White,Endgames.King -> bk_same &&& same_knight &&& same_bishop
      | Endgames.White,Endgames.Knight -> wk_same &&& bk_same &&& same_bishop &&& equal_var (18,0) (18,1)
      | Endgames.White,Endgames.Bishop -> wk_same &&& bk_same &&& same_knight &&& equal_var (25,0) (25,1)
      | Endgames.Black,Endgames.King -> wk_same
      | _ -> f
    let move color piece _ dest promotion =
      if promotion <> None then f else
      let dest = square dest in
      match color,piece with
      | Endgames.White,Endgames.King -> positions.(1).(0).(dest)
      | Endgames.White,Endgames.Knight -> positions.(1).(2).(dest)
      | Endgames.White,Endgames.Bishop -> positions.(1).(3).(dest)
      | Endgames.Black,Endgames.King ->
          let takes_n = knights.(0).(dest) and takes_b = bishops.(0).(dest) in
          let updates = any [
            not' takes_n &&& not' takes_b &&& same_knight &&& same_bishop;
            takes_n &&& captured 1 18 &&& positions.(1).(2).(0) &&& same_bishop;
            takes_b &&& captured 1 25 &&& positions.(1).(3).(0) &&& same_knight] in
          positions.(1).(1).(dest) &&& updates
      | _ -> f
    let en_passant_right _ _ = f
    let en_passant _ _ _ = f
    let castle_right _ _ = f
    let castle _ _ _ = f
    let pawn_start_rank = function Endgames.White -> 1 | Endgames.Black -> 6
    let promotion_rank = function Endgames.White -> 7 | Endgames.Black -> 0
  end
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
  let vars_next = VarsSet.from_list (vars 1)
  let to_next = VarsMap.from_list (List.init 26 (fun bit -> (bit,0),(bit,1)))
  let before relation target = remove_variables vars_next (relation &&& rename_variables to_next target)
  let assign p (bit,board) =
    if board <> 0 then invalid_arg "état suivant";
    let value, offset =
      if bit < 6 then p.white_king,0
      else if bit < 12 then p.black_king,6
      else if bit < 18 then Option.value p.knight ~default:0,12
      else if bit = 18 then (if p.knight = None then 1 else 0),18
      else if bit < 25 then Option.value p.bishop ~default:0,19
      else (if p.bishop = None then 1 else 0),25 in
    value land (1 lsl (bit-offset)) <> 0
  let is_valid p =
    let inside s = s >= 0 && s < 64 in
    inside p.white_king && inside p.black_king &&
    Option.fold ~none:true ~some:inside p.knight && Option.fold ~none:true ~some:inside p.bishop &&
    let states,_ = valid 0 p.turn in fetch (assign p) states
  type layer_count = { turn : turn; plies : int; positions : int }
  type report = { complete : bool; white_layers : B.t list; black_layers : B.t list;
                  white_valid : B.t; black_valid : B.t; drawn_black : B.t }
  let build ?max_plies ?on_layer () =
    (match max_plies with Some n when n < 0 -> invalid_arg "max_plies négatif" | _ -> ());
    let vw,_ = valid 0 White and vb,check = valid 0 Black in
    let tw = raw_transitions White and tb = raw_transition_piece Black Endgames.King in
    let before_white target = any (List.map (fun relation -> before relation target) tw) in
    let has_black = before tb vw in
    let checkmate = vb &&& check &&& active 0 &&& not' has_black in
    let can_capture = before tb (vw &&& not' (active 0)) in
    let drawn_black = vb &&& (not' (active 0) ||| can_capture ||| (not' check &&& not' has_black)) in
    let notify turn plies before after = match on_layer with
      | None -> ()
      | Some callback -> callback {turn; plies; positions=count (vars 0) (after &&& not' before)} in
    notify Black 0 f checkmate;
    let within n = match max_plies with None -> true | Some max -> n <= max in
    let rec loop index white black black_front whites blacks =
      if not (within (2*index-1)) then
        {complete=false; white_layers=List.rev whites; black_layers=List.rev blacks; white_valid=vw; black_valid=vb; drawn_black}
      else
      let white' = white ||| (vw &&& before_white black_front) in
      notify White (2*index-1) white white';
      if not (within (2*index)) then
        {complete=false; white_layers=List.rev (white'::whites); black_layers=List.rev blacks; white_valid=vw; black_valid=vb; drawn_black}
      else
      let black' = black ||| (vb &&& has_black &&& not' (before tb (vw &&& not' white'))) in
      notify Black (2*index) black black';
      if equals white white' && equals black black' then
        {complete=true; white_layers=List.rev whites; black_layers=List.rev blacks; white_valid=vw; black_valid=vb; drawn_black}
      else loop (index+1) white' black' (black' &&& not' black) (white'::whites) (black'::blacks)
    in loop 1 f checkmate checkmate [f] [checkmate]
  let complete r = r.complete
  let outcome r p =
    if not (is_valid p) then invalid_arg "Position illégale";
    let layers = if p.turn = White then r.white_layers else r.black_layers in
    let rec find i = function
      | [] -> if r.complete || p.knight = None || p.bishop = None ||
                 (p.turn = Black && fetch (assign p) r.drawn_black) then Draw else Unknown
      | layer::rest -> if fetch (assign p) layer then Mate_in (if p.turn = White then 2*i-1 else 2*i)
        else find (i+1) rest in
    find 0 layers
  let layer_counts r =
    let exact turn layers =
      let rec loop previous i = function
        | [] -> []
        | head::tail ->
            let n = count (vars 0) head in
            let rest = loop n (i+1) tail in
            if turn = White && i = 0 then rest else
            {turn; plies=(if turn = White then 2*i-1 else 2*i); positions=n-previous} :: rest in
      loop 0 0 layers in
    List.sort (fun a b -> Int.compare a.plies b.plies)
      (exact White r.white_layers @ exact Black r.black_layers)
  let exact_mates r turn plies =
    if plies < 0 || (turn = White && plies mod 2 <> 1) ||
       (turn = Black && plies mod 2 <> 0) then invalid_arg "distance incompatible avec le trait";
    let index = if turn = White then (plies+1)/2 else plies/2 in
    let layers = if turn = White then r.white_layers else r.black_layers in
    match List.nth_opt layers index with
    | None -> if r.complete then Some f else None
    | Some current ->
        let previous = if index = 0 then f else List.nth layers (index-1) in
        Some (current &&& not' previous)
  let draws r turn =
    if not r.complete then None else
    let valid, layers = if turn = White then r.white_valid,r.white_layers else r.black_valid,r.black_layers in
    Some (valid &&& not' (List.hd (List.rev layers)))
  let known_draws r turn =
    match draws r turn with
    | Some all -> all
    | None -> if turn = White then r.white_valid &&& not' (active 0) else r.drawn_black
  let iter_positions turn fn states =
    iter (fun bindings ->
      let bits = Array.make 26 false in
      List.iter (fun ((bit,_),value) -> bits.(bit) <- value) bindings;
      let field offset =
        let value = ref 0 in
        for bit=0 to 5 do if bits.(offset+bit) then value := !value lor (1 lsl bit) done;
        !value in
      fn {white_king=field 0; black_king=field 6;
          knight=(if bits.(18) then None else Some (field 12));
          bishop=(if bits.(25) then None else Some (field 19)); turn}) (vars 0) states
  let totals ?(present_only=false) r =
    let last = function [] -> f | xs -> List.hd (List.rev xs) in
    let ww = count (vars 0) (last r.white_layers) and bw = count (vars 0) (last r.black_layers) in
    let domain valid = if present_only then valid &&& active 0 else valid in
    let wv = count (vars 0) (domain r.white_valid) and bv = count (vars 0) (domain r.black_valid) in
    ww, (if r.complete then Some (wv-ww) else None), bw, (if r.complete then Some (bv-bw) else None)
end
