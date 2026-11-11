type result = Win | Lose | Draw | Unknown
type assessment = { result : result; distance : int option; terminal : bool }

let best_moves ~evaluate ~moves ~destination position =
  let current=evaluate position in
  match current.result with
  | Unknown -> None
  | _ when current.terminal -> Some []
  | result ->
      let suitable move =
        let next=evaluate (destination move) in
        let preserves_result=match result,next.result with
          | Win,Lose | Lose,Win | Draw,Draw -> true | _ -> false in
        preserves_result && (match result,current.distance with
          | (Win | Lose),Some n -> next.distance=Some (n-1)
          | _ -> true) in
      Some (List.filter suitable (moves position))

type 'a visited = { mem : 'a -> bool; add : 'a -> unit }
let list_visited ~equal () =
  let positions=ref [] in
  {mem=(fun p -> List.exists (equal p) !positions);add=(fun p -> positions := p :: !positions)}
let hashed_visited () =
  let positions=Hashtbl.create 64 in
  {mem=Hashtbl.mem positions;add=(fun p -> Hashtbl.replace positions p ())}

(* Le premier meilleur coup définit la ligne : l'appelant conserve la maîtrise
   de leur ordre. Une répétition est testée avant de développer la position. *)
let principal_variation ~visited ~best_moves ~destination position =
  let rec walk position reversed =
    if visited.mem position then Some (List.rev reversed,true) else begin
      visited.add position;
      match best_moves position with
      | None -> None
      | Some [] -> Some (List.rev reversed,false)
      | Some (move::_) -> walk (destination move) (move::reversed)
    end in
  walk position []
