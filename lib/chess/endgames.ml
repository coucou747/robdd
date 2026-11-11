(** Construction de relations de coups à partir d'un encodage du plateau.
    [frame] et [move] encodent ensemble la mise à jour d'un coup ordinaire ;
    [en_passant] et [castle] encodent celle de chaque coup spécial. *)
type color = White | Black
type piece = King | Queen | Rook | Bishop | Knight | Pawn
type board = Current | Next
type castle_side = King_side | Queen_side

module type Encoding = sig
  type bdd
  type var
  val variables : board -> var list
  val squares : Square.t list
  val at : board -> color -> piece -> Square.t -> bdd
  val occupied : board -> Square.t -> bdd
  val frame : color -> piece -> bdd
  val move : color -> piece -> Square.t -> Square.t -> piece option -> bdd
  val en_passant_right : color -> Square.t -> bdd
  val en_passant : color -> Square.t -> Square.t -> bdd
  val castle_right : color -> castle_side -> bdd
  val castle : color -> Square.t -> Square.t -> bdd
  val pawn_start_rank : color -> int
  val promotion_rank : color -> int
end

module Make (B : Robdds.Intf.S) (E : Encoding with type bdd = B.t and type var = B.var) = struct
  open B
  let other = function White -> Black | Black -> White
  let pieces = [King; Queen; Rook; Bishop; Knight; Pawn]
  let is_false x = equals x f
  let any xs = match List.filter (fun x -> not (is_false x)) xs with [] -> f | xs -> disj xs
  let all = function [] -> t | xs -> conj xs
  let at_color board color square = any (List.map (fun p -> E.at board color p square) pieces)
  let sign n = if n < 0 then -1 else if n > 0 then 1 else 0
  let between (x,y) (u,v) =
    let dx = sign (u-x) and dy = sign (v-y) in
    let n = max (abs (u-x)) (abs (v-y)) in
    List.init (max 0 (n-1)) (fun i -> x+(i+1)*dx, y+(i+1)*dy)
  let clear board a b = all (List.map (fun sq -> not' (E.occupied board sq)) (between a b))
  let attacks board color piece ((x,y) as a) ((u,v) as b) =
    let dx = abs (u-x) and dy = abs (v-y) in
    if a = b then f else match piece with
    | Knight -> if dx * dy = 2 then t else f
    | King -> if max dx dy = 1 then t else f
    | Pawn -> if dx = 1 && v-y = (if color = White then 1 else -1) then t else f
    | Rook -> if dx = 0 || dy = 0 then clear board a b else f
    | Bishop -> if dx = dy then clear board a b else f
    | Queen -> if dx = 0 || dy = 0 || dx = dy then clear board a b else f
  let attacked board color target =
    any (List.concat_map (fun from -> List.filter_map (fun piece ->
      let source = E.at board color piece from in
      if is_false source then None else
      let attack = attacks board color piece from target in
      if is_false attack then None else Some (source &&& attack)) pieces) E.squares)
  let safe board color =
    all (List.map (fun sq -> not' (E.at board color King sq &&& attacked board (other color) sq)) E.squares)
  let before relation target =
    let current = E.variables Current and next = E.variables Next in
    let rename = VarsMap.from_list (List.combine current next) in
    remove_variables (VarsSet.from_list next) (relation &&& rename_variables rename target)
  let transition ?(source=t) ?(target=t) ?(pieces=pieces) color =
    let dir = if color = White then 1 else -1 in
    let legal = target &&& safe Next color in
    let destinations = List.map (fun dest ->
      dest, not' (at_color Current color dest),
      not' (E.at Current (other color) King dest),
      E.occupied Current dest, at_color Current (other color) dest) E.squares in
    let one from_ piece (((x,y) as dest), no_friend, no_king, occupied, enemy) =
      let fx,fy = from_ in
      let normal_move promotion = E.move color piece from_ dest promotion in
      let promotions () = if y = E.promotion_rank color then
          any (List.map (fun p -> normal_move (Some p)) [Queen; Rook; Bishop; Knight])
        else normal_move None in
      let action = if piece <> Pawn then
        let attack = attacks Current color piece from_ dest in
        if is_false attack then f else attack &&& no_friend &&& no_king &&& normal_move None
      else if x = fx && y-fy = dir then not' occupied &&& promotions ()
      else if x = fx && fy = E.pawn_start_rank color && y-fy = 2*dir then
        not' (E.occupied Current (fx,fy+dir)) &&& not' occupied &&& normal_move None
      else if abs (x-fx) = 1 && y-fy = dir then
        let ep_rank = if color = White then 4 else 3 in
        let en_passant = if fy <> ep_rank then f else
          not' occupied &&& E.at Current (other color) Pawn (x,fy) &&&
          E.en_passant_right color dest &&& E.en_passant color from_ dest in
        (enemy &&& no_king &&& promotions ()) ||| en_passant
      else f in
      action in
    let moves = List.map (fun piece ->
      let frame = E.frame color piece in
      if is_false frame then f else
      let candidates = List.map (fun from_ ->
        let source = E.at Current color piece from_ in
        if is_false source then f else
        source &&& any (List.map (one from_ piece) destinations)) E.squares in
      let candidate = frame &&& any candidates in
      let candidate = candidate &&& legal in
      candidate &&& source) pieces in
    (* Le foncteur impose les cases initiales, les droits, la présence de la
       tour, les cases libres et la sécurité du roi, y compris au passage. *)
    let rank = if color = White then 0 else 7 in
    let castles = if not (List.mem King pieces) then [] else
      List.filter_map (fun (side, rook_x, dest_x) ->
      let from_ = 4,rank and dest = dest_x,rank in
      let rook = rook_x,rank and middle = 4 + sign (dest_x-4),rank in
      if not (List.for_all (fun sq -> List.mem sq E.squares)
                (from_ :: dest :: rook :: between from_ rook)) then None else
      let castle = E.castle color from_ dest in
      if is_false castle then None else
      Some (source &&& legal &&& E.at Current color King from_ &&&
            E.at Current color Rook rook &&& E.castle_right color side &&&
            all (List.map (fun sq -> not' (E.occupied Current sq)) (between from_ rook)) &&&
            not' (attacked Current (other color) from_) &&&
            not' (attacked Current (other color) middle) &&& castle))
      [King_side,7,6; Queen_side,0,2] in
    any (moves @ castles)
end
