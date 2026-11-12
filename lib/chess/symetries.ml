open Endgames
type transform = Identity | Rotate90 | Rotate180 | Rotate270 | MirrorFiles | MirrorRanks | Diagonal | AntiDiagonal
let transforms=[Identity;Rotate90;Rotate180;Rotate270;MirrorFiles;MirrorRanks;Diagonal;AntiDiagonal]
let apply g (x,y) = match g with
  | Identity->x,y | Rotate90->7-y,x | Rotate180->7-x,7-y | Rotate270->y,7-x
  | MirrorFiles->7-x,y | MirrorRanks->x,7-y | Diagonal->y,x | AntiDiagonal->7-y,7-x
let inverse = function Rotate90->Rotate270 | Rotate270->Rotate90 | g->g
(* Three complete trials on the eleven materials: see bench/canonical-chess.json. *)
let default_strategy = Robdds.Quotient.Transition
module Make (B:Robdds.Intf.S) (E:Encoding with type bdd=B.t and type var=B.var) = struct
  module Q=Robdds.Quotient.Make(B)
  open B
  let any=function []->f | xs->disj xs
  let pieces=[White,King;Black,King;White,Queen;White,Rook;White,Bishop;White,Knight;White,Pawn;
              Black,Queen;Black,Rook;Black,Bishop;Black,Knight;Black,Pawn]
  let squares=List.sort (fun (x,y) (a,b)->Int.compare (x+8*y) (a+8*b)) E.squares
  let auxiliary_squares=List.init 64 (fun s->s mod 8,s/8)
  let create ~variables ~domain =
    let started=Unix.gettimeofday () in
    let possible predicate=not (equals (domain &&& predicate) f) in
    let has_pawns=possible (any (List.concat_map (fun c->List.map (E.at Current c Pawn) squares) [White;Black])) in
    let castle=possible (any (List.concat_map (fun c->List.map (E.castle_right c) [King_side;Queen_side]) [White;Black])) in
    let group=if castle || equals domain f then [Identity] else if has_pawns then [Identity;MirrorFiles] else transforms in
    let group=List.filter (fun g->List.for_all (fun s->List.mem (apply g s) squares) squares) group in
    let observations g =
      let inv=inverse g in
      let cells=List.concat_map (fun (c,p)->List.map (fun sq->E.at Current c p (apply inv sq)) squares) pieces in
      let ep=List.concat_map (fun c->List.map (fun sq->E.en_passant_right c (apply inv sq)) auxiliary_squares) [White;Black] in
      let castle=List.concat_map (fun c->List.map (E.castle_right c) [Queen_side;King_side]) [White;Black] in
      Array.of_list (cells@ep@castle) in
    let original=observations Identity in
    let prefer_true=Array.init (Array.length original) (fun i->i < List.length pieces*List.length squares) in
    let context=Q.create ~variables ~domain ~observations:original ~images:(List.map observations group) ~prefer_true in
    context.stats.relation_seconds <- context.stats.relation_seconds +. Unix.gettimeofday () -. started;
    group,context
end
