type turn = White | Black
type position = { white_king : int; black_king : int; rook : int option; turn : turn }
type move = { piece : string; from_square : int; to_square : int; capture : bool; position : position }
type outcome = Mate_in of int | Draw

let square s =
  if String.length s <> 2 || s.[0] < 'a' || s.[0] > 'h' || s.[1] < '1' || s.[1] > '8' then
    invalid_arg ("Case invalide : " ^ s);
  Char.code s.[0] - Char.code 'a' + 8 * (Char.code s.[1] - Char.code '1')
let square_name s =
  if s < 0 || s >= 64 then invalid_arg "Case hors de l'échiquier";
  String.init 2 (function 0 -> Char.chr (Char.code 'a' + s mod 8) | _ -> Char.chr (Char.code '1' + s / 8))
let near a b = max (abs (a mod 8 - b mod 8)) (abs (a / 8 - b / 8)) <= 1
let rook_attacks r target blocker =
  let rx,ry = r mod 8,r / 8 and tx,ty = target mod 8,target / 8 in
  let bx,by = blocker mod 8,blocker / 8 in
  if rx = tx then not (bx = rx && min ry ty < by && by < max ry ty)
  else if ry = ty then not (by = ry && min rx tx < bx && bx < max rx tx)
  else false
let checked p = match p.rook with None -> false | Some r -> rook_attacks r p.black_king p.white_king
let valid p =
  let inside x = x >= 0 && x < 64 in
  inside p.white_king && inside p.black_king && not (near p.white_king p.black_king) &&
  (match p.rook with None -> true | Some r -> inside r && r <> p.white_king && r <> p.black_king) &&
  (p.turn <> White || not (checked p))
let neighbours = Array.init 64 (fun s ->
  List.init 64 Fun.id |> List.filter (fun t -> s <> t && near s t))
let moves p =
  if not (valid p) then invalid_arg "Position illégale";
  match p.rook, p.turn with
  | None, _ -> []
  | Some r, White ->
      let kings = List.filter_map (fun target ->
        if target = r || near target p.black_king then None else
        Some {piece="Roi blanc"; from_square=p.white_king; to_square=target; capture=false;
          position={p with white_king=target; turn=Black}}) neighbours.(p.white_king) in
      let x,y = r mod 8,r / 8 in
      let rook_moves = List.concat_map (fun (dx,dy) ->
        let rec ray x y acc =
          if x < 0 || x > 7 || y < 0 || y > 7 then List.rev acc else
          let target = x + 8*y in
          if target = p.white_king || target = p.black_king then List.rev acc else
          let m = {piece="Tour blanche"; from_square=r; to_square=target; capture=false;
            position={p with rook=Some target; turn=Black}} in
          ray (x+dx) (y+dy) (m::acc) in
        ray (x+dx) (y+dy) []) [1,0; -1,0; 0,1; 0,-1] in
      kings @ rook_moves
  | Some r, Black ->
      List.filter_map (fun target ->
        if near target p.white_king then None
        else if target = r then Some {piece="Roi noir"; from_square=p.black_king; to_square=target; capture=true;
          position={p with black_king=target; rook=None; turn=White}}
        else if rook_attacks r target p.white_king then None
        else Some {piece="Roi noir"; from_square=p.black_king; to_square=target; capture=false;
          position={p with black_king=target; turn=White}}) neighbours.(p.black_king)

(* 64 cases par roi et 65 valeurs pour la tour. La valeur 64 représente la
   capture : ses six bits de position sont alors canoniquement à zéro. *)
let count = 2 * 64 * 64 * 65
let encode p = (((p.white_king * 64 + p.black_king) * 65 + (match p.rook with None -> 64 | Some r -> r)) * 2) + (if p.turn = White then 0 else 1)
let decode i =
  let turn = if i land 1 = 0 then White else Black in
  let i = i / 2 in
  let r = i mod 65 and i = i / 65 in
  let black_king = i mod 64 and white_king = i / 64 in
  {white_king; black_king; rook=(if r=64 then None else Some r); turn}
type table = { distance : int array }
let build () =
  let degree = Array.make count 0 and incoming = Array.make count 0 in
  let distance = Array.make count (-2) in
  for i=0 to count-1 do
    let p = decode i in
    if valid p then begin
      distance.(i) <- -1;
      let next = moves p in
      degree.(i) <- List.length next;
      List.iter (fun m -> let j = encode m.position in incoming.(j) <- incoming.(j)+1) next
    end
  done;
  let offsets = Array.make (count+1) 0 in
  for i=0 to count-1 do offsets.(i+1) <- offsets.(i)+incoming.(i) done;
  let predecessors = Array.make offsets.(count) 0 in
  let cursor = Array.copy offsets in
  for i=0 to count-1 do
    if distance.(i) <> -2 then List.iter (fun m ->
      let j = encode m.position in
      predecessors.(cursor.(j)) <- i; cursor.(j) <- cursor.(j)+1) (moves (decode i))
  done;
  let remaining = Array.copy degree and maximum = Array.make count 0 in
  let queue = Array.make count 0 and head = ref 0 and tail = ref 0 in
  let enqueue i d = distance.(i) <- d; queue.(!tail) <- i; incr tail in
  for i=0 to count-1 do
    if distance.(i) = -1 && degree.(i) = 0 then
      let p = decode i in
      if p.turn = Black && checked p then enqueue i 0
  done;
  while !head < !tail do
    let child = queue.(!head) in incr head;
    let d = distance.(child) in
    for k=offsets.(child) to offsets.(child+1)-1 do
      let parent = predecessors.(k) in
      if distance.(parent) = -1 then begin
        if parent land 1 = 0 then enqueue parent (d+1)
        else begin
          remaining.(parent) <- remaining.(parent)-1;
          maximum.(parent) <- max maximum.(parent) d;
          if remaining.(parent) = 0 then enqueue parent (maximum.(parent)+1)
        end
      end
    done
  done;
  { distance }
let outcome table p =
  if not (valid p) then invalid_arg "Position illégale";
  match table.distance.(encode p) with -1 -> Draw | d when d >= 0 -> Mate_in d | _ -> assert false
let best_moves table p =
  let candidates = moves p in
  match outcome table p with
  | Mate_in 0 -> []
  | Mate_in n -> List.filter (fun m -> outcome table m.position = Mate_in (n-1)) candidates
  | Draw -> List.filter (fun m -> outcome table m.position = Draw) candidates
let principal_variation table p =
  let rec loop visited p acc =
    let i = encode p in
    if List.mem i visited then List.rev acc, true else
    match best_moves table p with
    | [] -> List.rev acc, false
    | m::_ -> loop (i::visited) m.position (m::acc)
  in loop [] p []
