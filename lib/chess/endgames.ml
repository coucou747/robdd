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
  module Symbolic = Symbolic_space.Make(B)
  (* [Make] sert aussi à composer deux espaces différents dans [Between] ;
     sa préimage à espace unique n'est alors pas utilisée. *)
  let projection = lazy (Symbolic.create ~source:(E.variables Current)
      ~target:(E.variables Current) ~target_next:(E.variables Next))
  let before relation target = Symbolic.before (Lazy.force projection) relation target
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

(** Classification commune des finales où les Blancs cherchent le mat et où
    [active] distingue le matériel encore suffisant pour mater. Les relations
    peuvent être partitionnées et ne sont pas obligatoirement restreintes aux
    états valides : le solveur applique ces contraintes aux deux extrémités. *)
type outcome = Mate_in of int | Draw | Unknown
type layer_count = { turn : color; plies : int; positions : int }

module type Game = sig
  type bdd
  type var
  type position
  type move
  val variables : board -> var list
  val valid : color -> bdd
  val black_in_check : bdd
  val active : bdd
  val relations : color -> bdd list
  val is_valid : position -> bool
  val turn : position -> color
  val assignment : position -> var -> bool
  val decode : color -> (var * bool) list -> position
  val move : position -> position -> move
  val destination : move -> position
  val compare_moves : move -> move -> int
  val equal_positions : position -> position -> bool
end

module Solver (B : Robdds.Intf.S)
    (G : Game with type bdd = B.t and type var = B.var) = struct
  open B
  module Symbolic = Symbolic_space.Make(B)
  module Predecessors = Minimax_predecessors.Make(B)
  let current = G.variables Current
  let projection = Symbolic.create ~source:current ~target:current ~target_next:(G.variables Next)
  let before = Symbolic.before projection
  let before_any = Symbolic.before_any projection
  type quotient = {domain:B.t;expand:B.t->B.t;preimage:color->B.t->B.t}
  type report = {
    complete : bool;
    white_layers : B.t list;
    black_layers : B.t list;
    white_won : B.t;
    black_won : B.t;
    white_valid : B.t;
    black_valid : B.t;
    drawn_black : B.t;
    white_relations : B.t list Lazy.t;
    black_relations : B.t list Lazy.t;
    expand:B.t->B.t;
    canonical_white_layers:B.t list;
    canonical_black_layers:B.t list;
    canonical_white_won:B.t; canonical_black_won:B.t;
    canonical_white_valid:B.t; canonical_black_valid:B.t;
  }
  let calculate ?quotient ?max_plies ?on_layer ~keep_layers () =
    (match max_plies with Some n when n < 0 -> invalid_arg "max_plies négatif" | _ -> ());
    let restrict s=match quotient with None->s | Some q->s &&& q.domain in
    let expand s=match quotient with None->s | Some q->q.expand s in
    let vw=restrict (G.valid White) and vb=restrict (G.valid Black) in
    let tw,tb=match quotient with None->G.relations White,G.relations Black | Some _->[],[] in
    let before_white,before_black=match quotient with
      | None->before_any tw,before_any tb | Some q->q.preimage White,q.preimage Black in
    let has_black = before_black vw in
    let initial = vb &&& G.black_in_check &&& G.active &&& not' has_black in
    (* Dans un calcul borné, seules ces nulles sont prouvées immédiatement.
       Le calcul complet obtient toutes les nulles par complément du point fixe. *)
    let drawn_black = match max_plies with
      | None -> f
      | Some _ ->
          let capture = before_black (vw &&& not' G.active) in
          vb &&& (not' G.active ||| capture ||| (not' G.black_in_check &&& not' has_black)) in
    let notify turn plies previous layer = match on_layer with
      | None -> ()
      | Some callback -> callback {turn; plies; positions=count current (expand (layer &&& not' previous))} in
    let report complete white black whites blacks = {
      complete; canonical_white_layers=List.rev whites; canonical_black_layers=List.rev blacks;
      canonical_white_won=white;canonical_black_won=black;canonical_white_valid=vw;canonical_black_valid=vb;
      white_layers=List.rev whites; black_layers=List.rev blacks;expand;
      white_won=white; black_won=black; white_valid=vw; black_valid=vb;
      drawn_black;
      white_relations=lazy(if Option.is_none quotient then tw else G.relations White);
      black_relations=lazy(if Option.is_none quotient then tb else G.relations Black)
    } in
    notify Black 0 f initial;
    let within n = match max_plies with None -> true | Some limit -> n <= limit in
    let rec loop index white black black_front whites blacks =
      if not (within (2*index-1)) then report false white black whites blacks else
      let white' = white ||| (vw &&& before_white black_front) in
      notify White (2*index-1) white white';
      let whites' = if keep_layers then white'::whites else whites in
      if not (within (2*index)) then report false white' black whites' blacks else
      let black' = black ||| (vb &&& has_black &&& not' (Predecessors.escaping ~before:before_black ~valid:vw ~winning:white')) in
      notify Black (2*index) black black';
      if equals white white' && equals black black' then report true white black whites blacks
      else loop (index+1) white' black' (black' &&& not' black) whites'
          (if keep_layers then black'::blacks else blacks)
    in loop 1 f initial initial (if keep_layers then [f] else []) (if keep_layers then [initial] else [])
  let build ?quotient ?max_plies ?on_layer () = calculate ?quotient ?max_plies ?on_layer ~keep_layers:true ()
  let complete r = r.complete
  let totals ?(active_only=false) r =
    let domain valid = if active_only then valid &&& G.active else valid in
    let ww = count current (r.expand r.white_won) and bw = count current (r.expand r.black_won) in
    let wv = count current (r.expand (domain r.white_valid)) and bv = count current (r.expand (domain r.black_valid)) in
    ww, (if r.complete then Some (wv-ww) else None), bw, (if r.complete then Some (bv-bw) else None)
  let count_only ?quotient () = totals (calculate ?quotient ~keep_layers:false ())
  let outcome r p =
    if not (G.is_valid p) then invalid_arg "Position illégale";
    let turn = G.turn p in
    let layers = if turn = White then r.white_layers else r.black_layers in
    let assignment = G.assignment p in
    let rec find i = function
      | [] ->
          if r.complete || not (fetch assignment G.active) ||
             (turn = Black && fetch assignment (r.expand r.drawn_black)) then Draw else Unknown
      | layer::rest ->
          if fetch assignment (r.expand layer) then Mate_in (if turn = White then 2*i-1 else 2*i)
          else find (i+1) rest in
    find 0 layers
  let layer_counts r =
    let exact turn layers =
      let rec loop previous i = function
        | [] -> []
        | head::tail ->
            let n = count current (r.expand head) in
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
    | Some layer ->
        let previous = if index = 0 then f else List.nth layers (index-1) in
        Some (r.expand (layer &&& not' previous))
  let canonical_exact_mates r turn plies =
    exact_mates {r with expand=Fun.id;white_layers=r.canonical_white_layers;black_layers=r.canonical_black_layers} turn plies
  let canonical_totals ?(active_only=false) r =
    totals ~active_only {r with expand=Fun.id;white_valid=r.canonical_white_valid;black_valid=r.canonical_black_valid;
                              white_won=r.canonical_white_won;black_won=r.canonical_black_won}
  let draws r turn =
    if not r.complete then None else
    let valid, won = if turn = White then r.white_valid,r.white_won else r.black_valid,r.black_won in
    Some (r.expand (valid &&& not' won))
  let known_draws r turn =
    match draws r turn with
    | Some all -> all
    | None -> r.expand (if turn = White then r.white_valid &&& not' G.active else r.drawn_black)
  let iter_positions turn fn states = iter (fun bindings -> fn (G.decode turn bindings)) current states
  let moves r p =
    if not (G.is_valid p) then invalid_arg "Position illégale";
    let turn = G.turn p in
    let next_turn = if turn = White then Black else White in
    let relations = Lazy.force (if turn = White then r.white_relations else r.black_relations) in
    let next_valid = r.expand (if turn = White then r.black_valid else r.white_valid) in
    let state = Symbolic.singleton current (G.assignment p) in
    let successors = Symbolic.after_any ~target:next_valid projection relations state in
    let result = ref [] in
    iter_positions next_turn (fun next -> result := G.move p next :: !result) successors;
    List.sort G.compare_moves !result
  let evaluate r p =
    match outcome r p with
    | Unknown -> Optimal_play.{result=Unknown;distance=None;terminal=false}
    | Draw -> Optimal_play.{result=Draw;distance=None;terminal=false}
    | Mate_in n ->
        let result=if G.turn p=White then Optimal_play.Win else Optimal_play.Lose in
        Optimal_play.{result;distance=Some n;terminal=(n=0)}
  let best_moves r p =
    Optimal_play.best_moves ~evaluate:(evaluate r) ~moves:(moves r) ~destination:G.destination p
  let principal_variation r p =
    Optimal_play.principal_variation ~visited:(Optimal_play.list_visited ~equal:G.equal_positions ())
      ~best_moves:(best_moves r) ~destination:G.destination p

end

(** Deux espaces indépendants ; les ensembles cibles restent exprimés dans
    leurs propres variables courantes jusqu'au calcul de leur préimage. *)
module type Space = sig
  type bdd
  type var
  val variables : board -> var list
  val squares : Square.t list
  val at : board -> color -> piece -> Square.t -> bdd
  val occupied : board -> Square.t -> bdd
  val valid : board -> color -> bdd
  val en_passant_right : color -> Square.t -> bdd
  val castle_right : color -> castle_side -> bdd
end
module Fen (B : Robdds.Intf.S)
    (S : Space with type bdd = B.t and type var = B.var) = struct
  let of_bdd ~turn states =
    let open B in
    let current=S.variables Current in
    (* count traverses the graph, not its assignments, and requires its
       supplied variable universe to cover the support. Ignore its numeric
       value (which can overflow for large encodings). This rejects Next and
       auxiliary copies even when existential projection would be constant. *)
    (try ignore (count current states) with
     | Invalid_argument _ | Assert_failure _ ->
       invalid_arg "Fen.of_bdd: expected a Current-state set");
    let remaining=ref (states &&& S.valid Current turn) in
    if equals !remaining f then None else begin
      let assignment=List.map (fun v ->
        let low= !remaining &&& assertfalse v in
        let value=equals low f in
        remaining := if value then !remaining &&& asserttrue v else low;
        v,value) current in
      let get v=List.assoc v assignment in
      let holds b=fetch get b in
      let pieces=[King,'k';Queen,'q';Rook,'r';Bishop,'b';Knight,'n';Pawn,'p'] in
      let placement=Buffer.create 80 in
      for y=7 downto 0 do
        let empty=ref 0 in
        let flush ()=if !empty>0 then (Buffer.add_string placement (string_of_int !empty);empty:=0) in
        for x=0 to 7 do
          let found=List.find_map (fun color -> List.find_map (fun (piece,ch) ->
            if holds (S.at Current color piece (x,y)) then
              Some (if color=White then Char.uppercase_ascii ch else ch) else None) pieces) [White;Black] in
          match found with None -> incr empty | Some ch -> flush ();Buffer.add_char placement ch
        done;
        flush ();if y>0 then Buffer.add_char placement '/'
      done;
      let rights=Buffer.create 4 in
      List.iter (fun (c,s,ch) -> if holds (S.castle_right c s) then Buffer.add_char rights ch)
        [White,King_side,'K';White,Queen_side,'Q';Black,King_side,'k';Black,Queen_side,'q'];
      let rights=if Buffer.length rights=0 then "-" else Buffer.contents rights in
      let ep=match List.find_opt (fun sq -> holds (S.en_passant_right turn sq)) S.squares with
        | None -> "-" | Some (x,y) -> Printf.sprintf "%c%d" (Char.chr (97+x)) (y+1) in
      Some (Printf.sprintf "%s %s %s %s 0 1" (Buffer.contents placement)
        (if turn=White then "w" else "b") rights ep)
    end
end

module type Updates = sig
  type bdd
  val frame : color -> piece -> bdd
  val move : color -> piece -> Square.t -> Square.t -> piece option -> bdd
  val en_passant : color -> Square.t -> Square.t -> bdd
  val castle : color -> Square.t -> Square.t -> bdd
end
module Between (B : Robdds.Intf.S)
    (Source : Space with type bdd = B.t and type var = B.var)
    (Target : Space with type bdd = B.t and type var = B.var)
    (Update : Updates with type bdd = B.t) = struct
  let () =
    if List.sort_uniq Stdlib.compare Source.squares <> List.sort_uniq Stdlib.compare Target.squares then
      invalid_arg "espaces de plateaux différents"
  module Encoding = struct
    include Update
    type var = B.var
    let variables = function Current -> Source.variables Current | Next -> Target.variables Next
    let squares = Source.squares
    let at = function Current -> Source.at Current | Next -> Target.at Next
    let occupied = function Current -> Source.occupied Current | Next -> Target.occupied Next
    let en_passant_right = Source.en_passant_right
    let castle_right = Source.castle_right
    let pawn_start_rank = function White -> 1 | Black -> 6
    let promotion_rank = function White -> 7 | Black -> 0
  end
  module Rules = Make(B)(Encoding)
  module Symbolic = Symbolic_space.Make(B)
  let projection = Symbolic.create ~source:(Source.variables Current)
      ~target:(Target.variables Current) ~target_next:(Target.variables Next)
  let before = Symbolic.before projection
  let transition ?pieces color =
    Rules.transition ?pieces ~source:(Source.valid Current color)
      ~target:(Target.valid Next (if color = White then Black else White)) color
end

(** Valeurs relatives au joueur au trait. [draw] n'est le complément de W/L
    que lorsque le point fixe est complet. *)
type 'a classification = {
  valid : 'a; mate : 'a; stalemate : 'a; dead : 'a;
  win : 'a; lose : 'a; draw : 'a;
}
module Retrograde (B : Robdds.Intf.S) = struct
  open B
  module Predecessors = Minimax_predecessors.Make(B)
  type arc = { target : color -> B.t classification; preimage : color -> B.t -> B.t }
  type report = { white : B.t classification; black : B.t classification;
                  complete : bool; iterations : int }
  let other = function White -> Black | Black -> White
  let any = function [] -> f | xs -> disj xs
  let solve ?max_iterations ?on_iteration ~valid ~in_check ~dead ~internal ~exits () =
    (match max_iterations with Some n when n < 0 -> invalid_arg "max_iterations négatif" | _ -> ());
    let prepare color =
      let opponent = other color and domain = valid color in
      let external_has = any (List.map (fun a -> a.preimage color (a.target opponent).valid) exits) in
      let external_moves = Predecessors.union (List.map (fun a ->
        let target=a.target opponent in
        Predecessors.of_target ~before:(a.preimage color) ~valid:target.valid
          ~winning:target.win ~losing:target.lose) exits) in
      let has_move = external_has ||| internal color (valid opponent) in
      let mate = domain &&& in_check color &&& not' has_move in
      let stalemate = domain &&& not' (in_check color) &&& not' has_move in
      let dead = domain &&& dead color &&& not' (mate ||| stalemate) in
      let active = domain &&& not' (mate ||| stalemate ||| dead) in
      {valid=domain; mate; stalemate; dead; win=f; lose=mate; draw=stalemate ||| dead},
      (active,has_move,external_moves)
    in
    let white,wp = prepare White and black,bp = prepare Black in
    let step color (active,has_move,external_moves) old opponent =
      let internal_moves=Predecessors.of_target ~before:(internal color) ~valid:opponent.valid
          ~winning:opponent.win ~losing:opponent.lose in
      let incoming=Predecessors.union [external_moves;internal_moves] in
      let next=Predecessors.advance ~winning_domain:active ~losing_domain:(active &&& has_move)
          {winning=old.win;losing=old.lose} incoming in
      {old with win=next.winning;lose=next.losing}
    in
    let finish complete iterations white black =
      let finish values =
        if not (equals (values.win &&& values.lose) f) then failwith "partition W/L incohérente";
        if complete then {values with draw=values.valid &&& not' (values.win ||| values.lose)} else values in
      {white=finish white; black=finish black; complete; iterations}
    in
    let rec loop iterations white black =
      if Option.fold ~none:false ~some:(fun limit -> iterations >= limit) max_iterations then
        finish false iterations white black
      else
        let w = step White wp white black and b = step Black bp black white in
        Option.iter (fun callback -> callback (iterations+1) w b) on_iteration;
        if equals w.win white.win && equals w.lose white.lose &&
           equals b.win black.win && equals b.lose black.lose then finish true (iterations+1) w b
        else loop (iterations+1) w b
    in loop 0 white black
  let values report = function White -> report.white | Black -> report.black

  type distance_layer = Predecessors.values = { winning : B.t; losing : B.t }
  type distances = { white_layers : distance_layer array; black_layers : distance_layer array; expand:B.t->B.t }
  type distance_arc = { game : arc; layers : color -> int -> distance_layer }
  let canonical_at_most distances color plies =
    let layers=if color=White then distances.white_layers else distances.black_layers in
    if plies<0 then {winning=f;losing=f} else layers.(min plies (Array.length layers-1))
  let at_most distances color plies =
    let v=canonical_at_most distances color plies in
    {winning=distances.expand v.winning;losing=distances.expand v.losing}
  let transform_distances source ~map ~canonicalize ~expand =
    let convert layer = {winning=canonicalize (map (source.expand layer.winning));
                         losing=canonicalize (map (source.expand layer.losing))} in
    {white_layers=Array.map convert source.black_layers;
     black_layers=Array.map convert source.white_layers;expand}
  let distances ?(expand=Fun.id) ~report ~internal ~exits () =
    if not report.complete then invalid_arg "distances : classification incomplète";
    let initial color={winning=f;losing=(values report color).mate} in
    let covered color layer=
      let target=values report color in
      equals layer.winning target.win && equals layer.losing target.lose in
    (* Chaque itération ajoute exactement un demi-coup, même sur un arc externe.
       Une couche sans changement n'est pas une convergence : une destination
       externe peut n'être connue qu'à un horizon plus lointain. *)
    let step color horizon previous opponent =
      let final=values report color and enemy=values report (other color) in
      let external_moves=List.map (fun a ->
        let target=a.game.target (other color) and layer=a.layers (other color) (horizon-1) in
        Predecessors.of_target ~before:(a.game.preimage color) ~valid:target.valid
          ~winning:layer.winning ~losing:layer.losing) exits in
      let internal_moves=Predecessors.of_target ~before:(internal color) ~valid:enemy.valid
          ~winning:opponent.winning ~losing:opponent.losing in
      Predecessors.advance ~winning_domain:final.win ~losing_domain:final.lose previous
        (Predecessors.union (internal_moves::external_moves)) in
    let rec loop horizon w b whites blacks=
      if covered White w && covered Black b then
        {white_layers=Array.of_list (List.rev whites);black_layers=Array.of_list (List.rev blacks);expand}
      else
        let next_w=step White horizon w b and next_b=step Black horizon b w in
        loop (horizon+1) next_w next_b (next_w::whites) (next_b::blacks) in
    let w=initial White and b=initial Black in
    loop 1 w b [w] [b]
  let distance distances color assignment =
    let layers=if color=White then distances.white_layers else distances.black_layers in
    let contains i=fetch assignment (distances.expand layers.(i).winning) || fetch assignment (distances.expand layers.(i).losing) in
    let rec search lo hi=if lo=hi then lo else
      let mid=(lo+hi)/2 in if contains mid then search lo mid else search (mid+1) hi in
    let last=Array.length layers-1 in
    if contains last then Some (search 0 last) else None
end
