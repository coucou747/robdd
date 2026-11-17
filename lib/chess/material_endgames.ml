open Endgames

(* Le matériel décrit les types/couleurs, tandis que [placement] contient les
   cases dans le même ordre. Le trait reste hors du ROBDD : chaque table
   possède deux ensembles, un pour chaque joueur au trait. *)
type material = (color * piece) list
type position = { material : material; placement : int list; turn : color; en_passant : int option }
type value = Win | Lose | Draw | Unknown
type move = { color : color; piece : piece; from_square : int; to_square : int;
              promotion : piece option; capture : (color * piece * int) option; position : position }
let move (source : position) (target : position) =
  let entries p=List.map2 (fun (c,k) sq -> c,k,sq) p.material p.placement in
  let before=entries source and after=entries target in
  let removed=List.filter (fun entry -> not (List.mem entry after)) before in
  let added=List.filter (fun entry -> not (List.mem entry before)) after in
  let own=List.filter (fun (c,_,_) -> c=source.turn) removed in
  let captured=List.filter (fun (c,_,_) -> c<>source.turn) removed in
  match own,added,captured with
  | [color,piece,from_square],[(c,next_piece,to_square)],([] | [_]) when color=c && target.turn<>source.turn ->
      {color;piece;from_square;to_square;promotion=(if next_piece=piece then None else Some next_piece);
       capture=(match captured with [] -> None | [victim] -> Some victim | _ -> assert false);position=target}
  | _ -> invalid_arg "différence de positions incompatible avec un coup"

let other = function White -> Black | Black -> White
(* Les deux rois occupent toujours les premiers emplacements. Les autres
   pièces sont regroupées par couleur et type, indépendamment de leur case. *)
let key (color,piece) =
  if piece = King then (0, (if color = White then 0 else 1),0)
  else (1,(if color = White then 0 else 1),
        (match piece with Bishop -> 0 | Knight -> 1 | Rook -> 2 | Queen -> 3 | Pawn -> 4 | King -> assert false))
let compare_piece a b = compare (key a) (key b)
let normalize material =
  if List.length (List.filter ((=) (White,King)) material) <> 1 ||
     List.length (List.filter ((=) (Black,King)) material) <> 1 then invalid_arg "deux rois requis";
  List.sort compare_piece material
let material ?(color=White) ?(bishops=0) ?(knights=0) ?(rooks=0) ?(queens=0) ?(pawns=0) () =
  let extra = List.concat_map (fun (piece,n) ->
    if n < 0 then invalid_arg "nombre de pièces négatif";
    List.init n (fun _ -> color,piece)) [Bishop,bishops; Knight,knights; Rook,rooks; Queen,queens; Pawn,pawns] in
  normalize ((White,King)::(Black,King)::extra)
(* À l'intérieur d'un groupe de pièces identiques, trier les cases supprime
   les permutations qui représenteraient plusieurs fois la même position. *)
let position ?en_passant ~white_king ~black_king ~pieces ~turn () =
  if List.exists (fun (_,p,_) -> p=King) pieces then invalid_arg "roi supplémentaire";
  let entries = (White,King,white_king)::(Black,King,black_king)::pieces in
  let entries = List.sort (fun (c,p,s) (d,q,t) ->
    let cmp = compare_piece (c,p) (d,q) in if cmp=0 then Int.compare s t else cmp) entries in
  {material=List.map (fun (c,p,_) -> c,p) entries; placement=List.map (fun (_,_,s) -> s) entries;
   turn; en_passant}
(* Une capture diminue le premier terme ; une promotion sans capture diminue
   le second. Tout changement de matériel descend donc strictement ce rang. *)
let rank material = List.length material, List.length (List.filter (fun (_,p) -> p=Pawn) material)
let without index xs = List.filteri (fun i _ -> i <> index) xs
let promotions = [Queen;Rook;Bishop;Knight]
(* Sur-ensemble des matériels accessibles par un coup externe, y compris une
   promotion avec capture. La géométrie décidera ensuite si l'arc est non vide. *)
let dependencies input =
  let input = normalize input in
  let captures = List.mapi (fun i (_,p) -> if p=King then [] else [without i input]) input |> List.concat in
  let promote = List.mapi (fun i (color,p) -> if p<>Pawn then [] else
    List.concat_map (fun promoted ->
      let changed = List.mapi (fun j item -> if i=j then color,promoted else item) input in
      changed :: (List.mapi (fun j (c,q) ->
        if c=color || q=King then [] else [without j changed]) input |> List.concat)) promotions) input |> List.concat in
  List.sort_uniq Stdlib.compare (List.map normalize (captures @ promote))
(* Dédupliquer les dépendances transitives puis les ranger avant leurs
   utilisateurs. Les boucles de coups sans changement de matériel sont
   traitées séparément par le point fixe local. *)
let closure roots =
  let seen = Hashtbl.create 32 in
  let rec visit m = let m=normalize m in if not (Hashtbl.mem seen m) then begin
    Hashtbl.add seen m (); List.iter visit (dependencies m)
  end in
  List.iter visit roots;
  Hashtbl.to_seq_keys seen |> List.of_seq |> List.sort (fun a b ->
    let c=compare (rank a) (rank b) in if c=0 then Stdlib.compare a b else c)

let enumerate_materials ?(colors=[White;Black]) ~max_pieces () =
  if max_pieces < 2 || max_pieces > 32 then invalid_arg "nombre maximal de pièces";
  let types=List.concat_map (fun c -> List.map (fun p -> c,p)
      [Bishop;Knight;Rook;Queen;Pawn]) (List.sort_uniq compare colors) in
  let rec combinations remaining = function
    | [] -> [[]]
    | item::rest -> List.concat (List.init (remaining+1) (fun n ->
        List.map (fun tail -> List.init n (fun _ -> item) @ tail) (combinations (remaining-n) rest))) in
  combinations (max_pieces-2) types
  |> List.map (fun extras -> normalize ((White,King)::(Black,King)::extras))
  |> List.sort (fun a b -> let c=compare (rank a) (rank b) in if c=0 then Stdlib.compare a b else c)

module type Config = sig val max_pieces : int val squares : Square.t list end
type variable_order = Interleaved | Boards_separated | Coordinates_interleaved

(* La permutation porte sur le rang, jamais sur l'identité logique (bit,copie).
   compare et index utilisent le même rang, dans des sens opposés. L'ordre des
   bits à l'intérieur de chaque copie reste inchangé pour les renommages. *)
module Variables_with_copies (C : Config) (O : sig val order : variable_order val copies : int end) = struct
  type t = int * int
  let ()=if O.copies<>2 && O.copies<>3 then invalid_arg "nombre de copies"
  let width = 6*C.max_pieces+4
  let coordinate_rank bit =
    let square_bits=6*C.max_pieces in
    if bit>=square_bits then bit else
    let coordinate=bit/C.max_pieces and slot=bit mod C.max_pieces in
    let transformed=match coordinate with 0->0 | 3->1 | 1->2 | 4->3 | 2->4 | 5->5 | _->assert false in
    transformed*C.max_pieces+slot
  let rank (bit,copy) = match O.order with
    | Interleaved -> O.copies*bit+copy
    | Boards_separated -> copy*width+bit
    | Coordinates_interleaved -> O.copies*coordinate_rank bit+copy
  let compare a b = Int.compare (rank a) (rank b)
  let equal = (=)
  let pp f (bit,copy) = Format.fprintf f "%d:%d" bit copy
  let index (bit,copy) =
    if bit < 0 || bit >= width || copy < 0 || copy >= O.copies then invalid_arg "variable matérielle";
    O.copies*width-1-rank (bit,copy)
end
module Variables_with_order(C:Config)(O:sig val order:variable_order end) =
  Variables_with_copies(C)(struct let order=O.order let copies=Robdds.Quotient.copies Symetries.default_strategy end)
module Variables (C : Config) = Variables_with_order(C)(struct let order=Interleaved end)
module Make_with_options (B : Robdds.Intf.S with type var = int * int) (C : Config)
    (O:sig val strategy:Robdds.Quotient.strategy val copies:int end) = struct
  let () = if (O.copies<>2 && O.copies<>3) ||
    (O.strategy<>Robdds.Quotient.Uncanonicalized && O.copies<>3) then
    invalid_arg "La canonisation nécessite trois copies (sinon deux ou trois)"

  open B
  module Fields = Binary_fields.Make(B)
  module Symbolic = Symbolic_space.Make(B)
  let () =
    if C.max_pieces < 2 || C.max_pieces > 32 then invalid_arg "capacité matérielle";
    if List.sort_uniq compare C.squares <> List.sort compare C.squares ||
       List.exists (fun (x,y) -> x<0 || x>7 || y<0 || y>7) C.squares then invalid_arg "cases du plateau"
  let all = function [] -> t | xs -> conj xs
  let any = function [] -> f | xs -> disj xs
  let copy = function Current -> 0 | Next -> 1
  let square (x,y) = x+8*y
  (* Les six bits d'une case sont répartis entre les emplacements de pièces :
     bit 0 de toutes les pièces, puis bit 1, etc. Les emplacements inutilisés
     d'un petit matériel sont absents de sa liste de variables. *)
  let ep_bits board = List.init 4 (fun bit -> 6*C.max_pieces+bit,copy board)
  let ep board value = Fields.value (ep_bits board) value
  module type Assignment = sig
    include Endgames.Space with type bdd = B.t and type var = B.var
    val material : material
    val slots : (color * piece) array
    val has_ep : bool
    val on : board -> int -> int -> B.t
    val ep : board -> int -> B.t
    val in_check : board -> color -> B.t
    val dead : color -> B.t
    val assignment : position -> B.var -> bool
    val decode : color -> (B.var * bool) list -> position
  end
  module Space_with_copies (P:sig val current:int val next:int end) (M : sig val material : material end) = struct
    let copy=function Current->P.current | Next->P.next
    let logical=function Current->0 | Next->1
    let bits slot board=List.init 6 (fun bit->bit*C.max_pieces+slot,copy board)
    let ep_bits board=List.init 4 (fun bit->6*C.max_pieces+bit,copy board)
    let raw_ep board value=Fields.value (ep_bits board) value
    type bdd = B.t
    type var = B.var
    let material=normalize M.material
    let () = if List.length material > C.max_pieces then invalid_arg "matériel hors capacité"
    let slots=Array.of_list material
    (* Une prise en passant exige un pion de chaque couleur. Si ce matériel
       le permet, 0 signifie « aucun droit » et 1..8 désignent les fichiers a..h.
       Le rang de la case de prise se déduit du joueur au trait. *)
    let has_ep=List.mem (White,Pawn) material && List.mem (Black,Pawn) material
    let ep board value = if has_ep then raw_ep board value else if value=0 then t else f
    let variables board =
      List.concat (List.init 6 (fun bit -> List.init (Array.length slots) (fun slot -> bit*C.max_pieces+slot,copy board))) @
      (if has_ep then ep_bits board else [])
    let squares=C.squares
    let positions=Array.init O.copies (fun board -> Array.init (Array.length slots) (fun slot ->
      Array.init 64 (fun value->Fields.value (List.init 6 (fun bit->bit*C.max_pieces+slot,board)) value)))
    let on board slot sq = positions.(copy board).(slot).(sq)
    let at_cache=Hashtbl.create 256
    let at board color piece sq =
      match Hashtbl.find_opt at_cache (board,color,piece,sq) with Some result -> result | None ->
      let result=any (Array.to_list (Array.mapi (fun i item ->
        if item=(color,piece) then on board i (square sq) else f) slots)) in
      Hashtbl.add at_cache (board,color,piece,sq) result;result
    let occupancy=Array.init O.copies (fun board -> Array.init 64 (fun sq ->
      any (List.init (Array.length slots) (fun i -> positions.(board).(i).(sq)))))
    let occupied board sq = occupancy.(copy board).(square sq)
    let en_passant_right color (x,y) = if y=(if color=White then 5 else 2) then ep Current (x+1) else f
    let castle_right _ _ = f
    (* Réutiliser les attaques des règles communes pour tester les échecs.
       Les callbacks de mise à jour sont désactivés ici : les transitions
       effectives seront construites avec deux espaces dans [Transition]. *)
    module Geometry = Endgames.Make(B)(struct
      type bdd=B.t
      type var=B.var
      let variables=variables
      let squares=squares
      let at=at
      let occupied=occupied
      let frame _ _=f
      let move _ _ _ _ _=f
      let en_passant_right=en_passant_right
      let en_passant _ _ _=f
      let castle_right=castle_right
      let castle _ _ _=f
      let pawn_start_rank=function White -> 1 | Black -> 6
      let promotion_rank=function White -> 7 | Black -> 0
    end)
    let checks=Array.init 2 (fun i ->
      let board=if i=0 then Current else Next in
      lazy (not' (Geometry.safe board White)),lazy (not' (Geometry.safe board Black)))
    let in_check board color = let w,b=checks.(logical board) in Lazy.force (if color=White then w else b)
    let less a b board = Fields.less (bits a board) (bits b board)
    (* Contraintes de placement indépendantes du trait : cases du domaine,
       absence de superposition, rangs des pions et ordre des pièces identiques. *)
    let coherent board =
      let inside=all (List.init (Array.length slots) (fun i -> any (List.map (fun sq -> on board i (square sq)) squares))) in
      let pairs=List.concat (List.init (Array.length slots) (fun i ->
        List.init i (fun j -> not' (Fields.equal (bits i board) (bits j board))))) in
      let pawns=Array.to_list (Array.mapi (fun i (_,p) -> if p<>Pawn then t else
        any (List.filter_map (fun ((_,y) as sq) -> if y=0 || y=7 then None else Some (on board i (square sq))) squares)) slots) in
      let canonical=List.init (max 0 (Array.length slots-1)) (fun i ->
        if slots.(i)=slots.(i+1) then less i (i+1) board else t) in
      all (inside::pairs @ pawns @ canonical)
    (* Le roi qui vient de jouer doit être à l'abri ; le roi au trait peut
       être en échec. Un droit EP exige aussi le pion adverse après son double
       pas, avec ses cases de départ et de passage désormais vides. *)
    let valid_cache=Array.init 2 (fun i -> lazy (
      let board=if i=0 then Current else Next in
      let coherent=coherent board in
      let one color =
        let ep_valid=if not has_ep then t else
          ep board 0 ||| any (List.init 8 (fun file ->
            let last=other color in
            let row,start,passed=if last=White then 3,1,2 else 4,6,5 in
            ep board (file+1) &&& at board last Pawn (file,row) &&&
            not' (occupied board (file,start)) &&& not' (occupied board (file,passed)))) in
        coherent &&& not' (in_check board (other color)) &&& ep_valid in
      one White,one Black))
    let valid board color = let w,b=Lazy.force valid_cache.(logical board) in if color=White then w else b
    (* Le théorème du matériel insuffisant vaut sur l'échiquier complet.
       Sur un sous-plateau de test, laisser le point fixe décider : supprimer
       des cases pourrait supprimer des échappatoires au roi. *)
    let dead _ = match List.filter (fun (_,p) -> p<>King) material with
      | [] -> t
      | [_,Bishop] | [_,Knight] when List.length C.squares=64 -> t
      | _ -> f
    let assignment p (bit,board) =
      if board<>0 then invalid_arg "affectation source attendue";
      if bit >= 6*C.max_pieces then
        let value=Option.fold ~none:0 ~some:((+) 1) p.en_passant in
        Fields.bit value (bit-6*C.max_pieces)
      else
        let slot=bit mod C.max_pieces and digit=bit/C.max_pieces in
        Fields.bit (List.nth p.placement slot) digit
    let decode turn bindings =
      let get=Fields.bindings bindings in
      let placement=List.init (Array.length slots) (fun slot -> Fields.decode get (bits slot Current)) in
      let ep_value=if has_ep then Fields.decode get (ep_bits Current) else 0 in
      {material;placement;turn;en_passant=(if ep_value=0 then None else Some (ep_value-1))}

  end
  module Space(M:sig val material:material end)=Space_with_copies(struct let current=0 let next=1 end)(M)
  let spaces=Hashtbl.create 32
  let space_at current next material =
    let material=normalize material in
    let key=material,current,next in
    match Hashtbl.find_opt spaces key with Some s->s | None->
    let module S=Space_with_copies(struct let current=current let next=next end)(struct let material=material end) in
    let s=(module S:Assignment) in Hashtbl.add spaces key s;s
  let space material=space_at 0 1 material

  module Transition_with_copies (P:sig val current:int val next:int end) (S : Assignment) (D : Assignment) = struct
    let same source target=Fields.equal
      (List.init 6 (fun bit->bit*C.max_pieces+source,P.current))
      (List.init 6 (fun bit->bit*C.max_pieces+target,P.next))
    let equalities=Array.init (Array.length S.slots) (fun i -> Array.init (Array.length D.slots) (same i))
    (* Les survivants gardent leur ordre ; seule la pièce déplacée doit être
       réinsérée dans son groupe, éventuellement après une promotion. *)
    let mappings mover captured promotion =
      let entries=Array.to_list (Array.mapi (fun i (c,p) -> i,(c,(if i=mover then Option.value promotion ~default:p else p))) S.slots)
        |> List.filter (fun (i,_) -> Some i <> captured) in
      if normalize (List.map snd entries) <> D.material then [] else
      let moving=List.assoc mover entries in
      let destinations=List.init (Array.length D.slots) Fun.id |> List.filter (fun i -> D.slots.(i)=moving) in
      List.map (fun target ->
        let used=Hashtbl.create 8 in Hashtbl.add used target ();
        List.map (fun (i,item) -> if i=mover then i,target else
          let j=List.find (fun j -> not (Hashtbl.mem used j) && D.slots.(j)=item)
              (List.init (Array.length D.slots) Fun.id) in
          Hashtbl.add used j ();i,j) entries) destinations
    (* Pour chaque déplacement/capture/promotion, mémoriser les égalités qui
       immobilisent les survivants dans leurs nouveaux emplacements. Les cases
       de départ et d'arrivée seront ajoutées pour chaque coup concret. *)
    let templates=Hashtbl.create 32
    let templates mover captured promotion =
      match Hashtbl.find_opt templates (mover,captured,promotion) with Some t -> t | None ->
      let result=List.map (fun mapping ->
        let moved=List.assoc mover mapping in
        let frame=all (List.filter_map (fun (i,j) -> if i=mover then None else Some equalities.(i).(j)) mapping) in
        moved,frame) (mappings mover captured promotion) in
      Hashtbl.add templates (mover,captured,promotion) result;result
    let update_ep kind (_,fy) (x,y) =
      D.ep Next (if D.has_ep && kind=Pawn && abs (y-fy)=2 then x+1 else 0)
    (* Cette couche ne décrit que la correspondance entre les deux encodages.
       [Endgames.Between] impose la géométrie, les obstacles et la sécurité du
       roi. En passant, la victime se trouve à côté du pion, pas sur sa case
       d'arrivée ; le droit EP suivant est créé par un double pas, sinon effacé. *)
    let action color kind from_ dest promotion en_passant =
      let destination=square dest in
      any (Array.to_list (Array.mapi (fun mover item -> if item<>(color,kind) then f else
        let victims=if en_passant then
            Array.to_list (Array.mapi (fun j item -> if item=(other color,Pawn) then Some j else None) S.slots) |> List.filter_map Fun.id |> List.map Option.some
          else None :: (Array.to_list (Array.mapi (fun j (c,p) ->
            if c<>color && p<>King then Some j else None) S.slots) |> List.filter_map Fun.id |> List.map Option.some) in
        let choices=List.map (fun victim ->
          let capture=match victim with None -> not' (S.occupied Current dest)
            | Some j -> let sq=if en_passant then let x,_=dest and _,y=from_ in square (x,y) else destination in
                S.on Current j sq in
          let updates=List.map (fun (j,frame) -> frame &&& D.on Next j destination) (templates mover victim promotion) in
          capture &&& any updates) victims in
        S.on Current mover (square from_) &&& any choices) S.slots)) &&& update_ep kind from_ dest
    module Update = struct
      type bdd=B.t
      let frame color piece = if Array.exists ((=) (color,piece)) S.slots then t else f
      let move color kind from_ dest promotion = action color kind from_ dest promotion false
      let en_passant color from_ dest = action color Pawn from_ dest None true
      let castle _ _ _=f
    end
    module Rules=Endgames.Between(B)(S)(D)(Update)
    let relations=Array.init 2 (fun i -> lazy (Rules.transition (if i=0 then White else Black)))
    let relation color=Lazy.force relations.(if color=White then 0 else 1)
    let before color target = Rules.before (relation color) target
  end
  type transition = { target_material : material; relation : color -> B.t; before : color -> B.t -> B.t }
  let transitions=Hashtbl.create 64
  let transition source target =
    let source=normalize source and target=normalize target in
    match Hashtbl.find_opt transitions (source,target) with Some arc -> arc | None ->
    let module S=(val space source : Assignment) in
    let module D=(val space target : Assignment) in
    let module T=Transition_with_copies(struct let current=0 let next=1 end)(S)(D) in
    let arc={target_material=D.material; relation=T.relation; before=T.before} in
    Hashtbl.add transitions (source,target) arc;arc
  module Q=Robdds.Quotient.Make(B)
  let contexts=Hashtbl.create 16
  let context material = match Hashtbl.find_opt contexts material with
    | Some value->value
    | None->
      let module S=(val space material:Assignment) in
      let module E=struct
        include S
        let frame _ _=f let move _ _ _ _ _=f
        let en_passant _ _ _=f let castle _ _ _=f
        let pawn_start_rank=function White->1|Black->6
        let promotion_rank=function White->7|Black->0
      end in
      let module Y=Symetries.Make(B)(E) in
      let variables copy=List.map (fun (bit,_)->bit,copy) (S.variables Current) in
      let group,c=Y.create ~variables ~domain:(S.valid Current White ||| S.valid Current Black) in
      Hashtbl.add contexts material (group,c);group,c
  let expand material states = if O.strategy=Robdds.Quotient.Uncanonicalized then states
    else Q.expand (snd (context material)) states
  let canonical_domain material states = if O.strategy=Robdds.Quotient.Uncanonicalized then states
    else states &&& Q.is_canonical (snd (context material)) 0
  let canonical_arcs=Hashtbl.create 32
  let canonical_before source target =
    if O.strategy=Robdds.Quotient.Uncanonicalized then (transition source target).before else
    match Hashtbl.find_opt canonical_arcs (source,target) with Some f->f | None->
    let module S=(val space_at 2 1 source:Assignment) in
    let module D=(val space_at 2 1 target:Assignment) in
    let module T=Transition_with_copies(struct let current=2 let next=1 end)(S)(D) in
    let sg,sc=context source and tg,tc=context target in
    (* An empty descendant has no orbit to preserve. Its conservative identity
       group must not reject an otherwise valid capture/promotion family. *)
    if not (equals tc.canonical f) && not (List.for_all (fun g->List.mem g tg) sg) then
      invalid_arg "groupes incompatibles pour une capture/promotion";
    let arcs=Array.init 2 (fun i->Q.arc O.strategy ~source:sc ~target:tc
      ~relation:(lazy (T.relation (if i=0 then White else Black)))) in
    let before color states=arcs.(if color=White then 0 else 1).before states in
    Hashtbl.add canonical_arcs (source,target) before;before
  module Solver=Endgames.Retrograde(B)
  type table = { material : material; states : (module Assignment); report : Solver.report; canonical_report : Solver.report;
                 mutable distances : Solver.distances option }
  let canonical_values table color=Solver.values table.canonical_report color
  let map_classification f (v:B.t classification) =
    {valid=f v.valid;mate=f v.mate;stalemate=f v.stalemate;dead=f v.dead;win=f v.win;lose=f v.lose;draw=f v.draw}
  let values table color=Solver.values table.report color
  let canonical_at_most table color plies=Solver.canonical_at_most (Option.get table.distances) color plies
  let at_most table color plies=
    let v=canonical_at_most table color plies in
    {Solver.winning=expand table.material v.winning;losing=expand table.material v.losing}
  let solved=Hashtbl.create 32
  let color_swap_material material = normalize (List.map (fun (color,piece)->other color,piece) material)
  let color_swap_preserves_board =
    List.for_all (fun (x,y) -> List.mem (7-x,7-y) C.squares) C.squares
  let mirrored_material material = Stdlib.compare material (color_swap_material material) > 0
  (* Relation entre l'encodage source et l'encodage cible après rotation de
     180 degrés et échange des couleurs. Le trait est hors ROBDD. *)
  let color_swap_conversion source target =
    let module S=(val space_at 0 1 source:Assignment) in
    let module D=(val space_at 0 1 target:Assignment) in
    let occurrences slots item =
      let found=ref [] in
      Array.iteri (fun i x->if x=item then found:=i::!found) slots;
      List.rev !found in
    let pairs=Array.to_list (Array.mapi (fun i item ->
      let n=List.length (List.filteri (fun j x->j<i && x=item) (Array.to_list S.slots)) in
      let target_item=(other (fst item),snd item) in
      let target_slot=List.nth (occurrences D.slots target_item) n in
      List.init 6 (fun bit -> ((bit*C.max_pieces+i,0),(bit*C.max_pieces+target_slot,1)))
    ) S.slots) |> List.concat in
    (* Les six bits de l'index 0..63 sont tous inversés par s -> 63-s. *)
    let relation=all (List.map (fun (a,b)->not' (equal_var a b)) pairs) in
    let relation=if S.has_ep then relation &&& any (List.init 9 (fun value ->
      ep Current value &&& D.ep Next (if value=0 then 0 else 9-value))) else relation in
    let target_variables=List.map (fun (bit,_) -> (bit,1),(bit,0)) (D.variables Current) in
    let rename=B.VarsMap.from_list target_variables in
    let map states =
      let joined=and_exists (VarsSet.from_list (S.variables Current)) states relation in
      rename_variables rename joined in
    map
  (* Résoudre les descendants avant le point fixe courant. Chaque arc externe
     transporte leurs ensembles W/L/D dans les variables de la source grâce
     à sa préimage ; seuls les coups internes participent encore à l'itération. *)
  let rec solve ?(distances=false) ?on_material input =
    let material=normalize input in
    let cached=Hashtbl.find_opt solved material in
    match cached with
    | Some table when not distances || Option.is_some table.distances -> table
    | _ ->
    let mirror=color_swap_material material in
    if color_swap_preserves_board && mirror<>material && mirrored_material material then begin
      let source=solve ~distances ?on_material mirror in
      (* L'extraction des coups consulte les tables des descendants dans les
         couleurs d'origine, y compris après une promotion. *)
      List.iter (fun m -> ignore (solve ~distances ?on_material m)) (dependencies material);
      let map=color_swap_conversion mirror material in
      let module D=(val space material:Assignment) in
      let canonicalize states=canonical_domain material states in
      let convert=map_classification map and convert_canonical=map_classification (fun x->canonicalize (map x)) in
      let report={source.report with Solver.white=convert source.report.black;
                                    black=convert source.report.white} in
      let converted_distances=Option.map (fun d -> Solver.transform_distances d ~map ~canonicalize ~expand:(expand material)) source.distances in
      let canonical_report={source.canonical_report with Solver.white=convert_canonical source.report.black;
        black=convert_canonical source.report.white} in
      let table={material;states=(module D);report;canonical_report;distances=converted_distances} in
      Hashtbl.replace solved material table;
      Option.iter (fun callback->callback table) on_material;
      table
    end else begin
    let module S=(val space material : Assignment) in
    let descendants=List.map (solve ~distances ?on_material) (dependencies material) in
    let inside=canonical_before material material in
    let exits=List.map (fun target ->
      {Solver.target=canonical_values target; preimage=canonical_before material target.material}) descendants in
    let table=match cached with Some table -> table | None ->
      let report=Solver.solve ~valid:(fun color->canonical_domain material (S.valid Current color)) ~in_check:(S.in_check Current)
          ~dead:S.dead ~internal:inside ~exits () in
      let canonical_report=report in
      let report={report with Solver.white=map_classification (expand material) report.white;
                              black=map_classification (expand material) report.black} in
      let table={material;states=(module S);report;canonical_report;distances=None} in
      Hashtbl.add solved material table;table in
    if distances then begin
      let exits=List.map2 (fun game target ->
        {Solver.game; layers=Solver.canonical_at_most (Option.get target.distances)}) exits descendants in
      table.distances <- Some (Solver.distances ~expand:(expand material) ~report:table.canonical_report ~internal:inside ~exits ())
    end;
    (* Les classifications et couches sont conservées, pas les relations. *)
    Hashtbl.filter_map_inplace (fun (source,_) arc -> if source=material then None else Some arc) transitions;
    Hashtbl.filter_map_inplace (fun (source,_) arc -> if source=material then None else Some arc) canonical_arcs;
    if Option.is_none cached then Option.iter (fun callback -> callback table) on_material;
    table
    end
  let solve_family ?(distances=false) ?on_material roots =
    List.iter (fun m -> ignore (space m)) roots;
    (* Toutes les finales à une pièce sont initialisées, avec KP résolu après
       les quatre promotions. Puis les dépendances des matériels demandés. *)
    let bases=if C.max_pieces=2 then [material ()] else
      List.map (fun p -> normalize [White,King;Black,King;White,p]) [Rook;Queen;Knight;Bishop;Pawn] in
    List.map (solve ~distances ?on_material) (closure (bases @ roots))
  let solve_up_to ?(distances=false) ?on_material ?colors ~max_pieces () =
    if max_pieces > C.max_pieces then invalid_arg "matériels hors capacité";
    List.map (solve ~distances ?on_material) (enumerate_materials ?colors ~max_pieces ())
  let solve_counts ?(distances=false) ?on_material ?bishops ?knights ?rooks ?queens ?pawns () =
    solve_family ~distances ?on_material [material ?bishops ?knights ?rooks ?queens ?pawns ()]
  let lookup material=Hashtbl.find_opt solved (normalize material)
  let is_valid (p : position) =
    let module S=(val space p.material : Assignment) in
    p.material=S.material && List.length p.placement=List.length p.material &&
    List.for_all (fun sq -> sq>=0 && sq<64) p.placement &&
    Option.fold ~none:true ~some:(fun x -> x>=0 && x<=7 && S.has_ep) p.en_passant &&
    fetch (S.assignment p) (S.valid Current p.turn)
  let outcome table (p : position) =
    if p.material<>table.material || not (is_valid p) then invalid_arg "position matérielle illégale";
    let module S=(val table.states : Assignment) in
    let v=values table p.turn in
    if fetch (S.assignment p) v.win then Win else if fetch (S.assignment p) v.lose then Lose
    else if fetch (S.assignment p) v.draw then Draw else Unknown
  let distance table p =
    ignore (outcome table p);
    let module S=(val table.states : Assignment) in
    match table.distances with
    | None -> invalid_arg "distances non calculées : utiliser solve ~distances:true"
    | Some distances -> Solver.distance distances p.turn (S.assignment p)
  (* Fixer la source, projeter chaque relation sur son espace destination,
     puis ramener les variables Next vers Current pour décoder les positions.
     Les destinations peuvent appartenir à des matériels différents. *)
  let successors (p : position) =
    let module S=(val space p.material : Assignment) in
    if not (is_valid p) then invalid_arg "position matérielle illégale";
    let fixed=Symbolic.singleton (S.variables Current) (S.assignment p) in
    List.concat_map (fun material ->
      let module D=(val space material : Assignment) in
      let projection=Symbolic.create ~source:(S.variables Current)
          ~target:(D.variables Current) ~target_next:(D.variables Next) in
      let arc=transition p.material material in
      let states=Symbolic.after projection (arc.relation p.turn) fixed in
      let result=ref [] in
      iter (fun bindings -> result := D.decode (other p.turn) bindings :: !result) (D.variables Current) states;
      !result) (p.material :: dependencies p.material)
    |> List.sort_uniq Stdlib.compare
  (* L'adaptateur fournit les valeurs de la bonne table après chaque coup ;
     la politique de sélection et le parcours sont indépendants des espaces. *)
  let evaluate table p =
    let result=match outcome table p with
      | Win -> Optimal_play.Win | Lose -> Optimal_play.Lose
      | Draw -> Optimal_play.Draw | Unknown -> Optimal_play.Unknown in
    let module S=(val table.states : Assignment) in
    let remaining=Option.bind table.distances (fun distances -> Solver.distance distances p.turn (S.assignment p)) in
    let v=values table p.turn in
    let terminal=fetch (S.assignment p) B.(v.mate ||| v.stalemate ||| v.dead) in
    Optimal_play.{result;distance=remaining;terminal}
  let best_moves table p =
    let evaluate_next (next : position)=evaluate (Option.get (lookup next.material)) next in
    (* Valider également que la table explicite correspond à la source. *)
    ignore (outcome table p);
    Option.get (Optimal_play.best_moves ~evaluate:evaluate_next ~moves:successors ~destination:Fun.id p)
  let principal_variation table p =
    let initial=outcome table p in
    if table.distances=None && (initial=Win || initial=Lose) then
      invalid_arg "ligne décisive : utiliser solve ~distances:true";
    let best (p : position)=Some (best_moves (Option.get (lookup p.material)) p) in
    Option.get (Optimal_play.principal_variation ~visited:(Optimal_play.hashed_visited ())
      ~best_moves:best ~destination:Fun.id p)
end

module Make(B:Robdds.Intf.S with type var=int*int)(C:Config)=
  Make_with_options(B)(C)(struct let strategy=Symetries.default_strategy let copies=Robdds.Quotient.copies strategy end)
