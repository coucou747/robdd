(** Construction de relations de coups à partir d'un encodage du plateau.
    Les fonctions [move], [en_passant] et [castle] encodent la mise à jour
    complète de l'état, y compris les droits et les pièces capturées. *)
type color = White | Black
type piece = King | Queen | Rook | Bishop | Knight | Pawn
type board = Current | Next

module type Encoding = sig
  type bdd
  type var
  val variables : board -> var list
  val squares : Square.t list
  val at : board -> color -> piece -> Square.t -> bdd
  val occupied : board -> Square.t -> bdd
  val move : color -> piece -> Square.t -> Square.t -> piece option -> bdd
  val en_passant : color -> Square.t -> Square.t -> bdd
  val castle : color -> Square.t -> Square.t -> bdd
  val pawn_start_rank : color -> int
  val promotion_rank : color -> int
end

module Make (B : Robdds.Intf.S) (E : Encoding with type bdd = B.t and type var = B.var) = struct
  open B
  let other = function White -> Black | Black -> White
  let pieces = [King; Queen; Rook; Bishop; Knight; Pawn]
  let any = function [] -> f | xs -> disj xs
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
    any (List.concat_map (fun from -> List.map (fun piece ->
      E.at board color piece from &&& attacks board color piece from target) pieces) E.squares)
  let safe board color =
    all (List.map (fun sq -> not' (E.at board color King sq &&& attacked board (other color) sq)) E.squares)
  let before relation target =
    let current = E.variables Current and next = E.variables Next in
    let rename = VarsMap.from_list (List.combine current next) in
    remove_variables (VarsSet.from_list next) (relation &&& rename_variables rename target)
  let transition color =
    let dir = if color = White then 1 else -1 in
    let one from_ ((x,y) as dest) piece =
      let fx,fy = from_ in
      let source = E.at Current color piece from_ in
      let no_friend = not' (at_color Current color dest) in
      let no_king = not' (E.at Current (other color) King dest) in
      let target = no_friend &&& no_king in
      let normal_move promotion = E.move color piece from_ dest promotion in
      let promotions () = if y = E.promotion_rank color then
          any (List.map (fun p -> normal_move (Some p)) [Queen; Rook; Bishop; Knight])
        else normal_move None in
      let action = if piece <> Pawn then attacks Current color piece from_ dest &&& target &&& normal_move None
      else if x = fx && y-fy = dir then not' (E.occupied Current dest) &&& promotions ()
      else if x = fx && fy = E.pawn_start_rank color && y-fy = 2*dir then
        not' (E.occupied Current (fx,fy+dir)) &&& not' (E.occupied Current dest) &&& normal_move None
      else if abs (x-fx) = 1 && y-fy = dir then
        (at_color Current (other color) dest &&& no_king &&& promotions ()) |||
        (not' (E.occupied Current dest) &&& E.en_passant color from_ dest)
      else f in
      source &&& action in
    let moves = List.concat_map (fun from_ -> List.concat_map (fun dest ->
      List.map (one from_ dest) pieces) E.squares) E.squares in
    (* [castle] fournit les droits et le déplacement des deux pièces ; les
       cases traversées doivent être libres et non attaquées. *)
    let castles = List.concat_map (fun ((x,y) as from_) -> List.filter_map (fun ((u,v) as dest) ->
      if y <> v || abs (u-x) <> 2 then None else
      let middle = x + sign (u-x), y in
      Some (E.at Current color King from_ &&& not' (E.occupied Current middle) &&&
            not' (E.occupied Current dest) &&& not' (attacked Current (other color) from_) &&&
            not' (attacked Current (other color) middle) &&& E.castle color from_ dest)) E.squares) E.squares in
    any (moves @ castles) &&& safe Next color
end
