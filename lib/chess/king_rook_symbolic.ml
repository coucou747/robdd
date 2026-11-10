(** Variables alternées entre état courant et suivant, pour garder compactes
    les égalités entre les deux copies. *)
module Var = struct
  type t = int * int
  let compare = Stdlib.compare
  let equal = (=)
  let pp f (bit,board) = Format.fprintf f "%d:%d" bit board
  let index (bit,board) =
    if bit < 0 || bit >= 19 || board < 0 || board > 1 then invalid_arg "variable roi-tour";
    37 - (2*bit+board)
end

module Make (B : Robdds.Intf.S with type var = Var.t) = struct
  open B
  let any = function [] -> f | xs -> disj xs
  let all = function [] -> t | xs -> conj xs
  let at board start square =
    all (List.init 6 (fun bit -> assertvar (start+bit,board) (square land (1 lsl bit) <> 0)))
  let eq_field start = all (List.init 6 (fun bit -> equal_var (start+bit,0) (start+bit,1)))
  let captured board = asserttrue (18,board)
  let present board = not' (captured board)
  let on board piece = Array.init 64 (at board piece)
  let nears a b = max (abs (a mod 8-b mod 8)) (abs (a/8-b/8)) <= 1
  let aligned a b = a mod 8 = b mod 8 || a/8 = b/8
  let between a b =
    let x,y = a mod 8,a/8 and u,v = b mod 8,b/8 in
    let sign n = if n < 0 then -1 else if n > 0 then 1 else 0 in
    let dx,dy = sign (u-x),sign (v-y) in
    List.init (max 0 (max (abs (u-x)) (abs (v-y))-1)) (fun i -> x+(i+1)*dx+8*(y+(i+1)*dy))
  let valid board turn =
    let wk = on board 0 and bk = on board 6 and rook = on board 12 in
    let separated = all (List.init 64 (fun a ->
      not' (wk.(a) &&& any (List.init 64 Fun.id |> List.filter (nears a) |> List.map (Array.get bk))))) in
    let no_overlap = all (List.init 64 (fun a -> not' (rook.(a) &&& (wk.(a) ||| bk.(a))))) in
    let canonical = at board 12 0 in
    let legal = separated &&& ((captured board &&& canonical) ||| (present board &&& no_overlap)) in
    let checks = any (List.init 64 (fun black -> bk.(black) &&&
      any (List.init 64 (fun r ->
        if black = r || not (aligned black r) then f else
        rook.(r) &&& all (List.map (fun sq -> not' wk.(sq)) (between black r)))))) &&& present board in
    let legal = if turn = King_rook.White then legal &&& not' checks else legal in
    legal, checks
  let transition turn =
    let wk = on 0 0 and bk = on 0 6 and rook = on 0 12 in
    let wk' = on 1 0 and bk' = on 1 6 and rook' = on 1 12 in
    let same_capture = equal_var (18,0) (18,1) in
    let king_moves at at' = any (List.init 64 (fun a -> at.(a) &&&
      any (List.init 64 Fun.id |> List.filter (fun b -> a <> b && nears a b) |> List.map (Array.get at')))) in
    let moves = match turn with
    | King_rook.White ->
        let km = king_moves wk wk' &&& eq_field 6 &&& eq_field 12 &&& same_capture in
        let rm = any (List.init 64 (fun a -> rook.(a) &&&
          any (List.init 64 (fun b ->
            if a = b || not (aligned a b) then f else
            rook'.(b) &&& all (List.map (fun sq -> not' (wk.(sq) ||| bk.(sq))) (between a b)))))) &&&
          eq_field 0 &&& eq_field 6 &&& same_capture in
        present 0 &&& (km ||| rm)
    | King_rook.Black ->
        let km = king_moves bk bk' &&& eq_field 0 in
        let no_capture = eq_field 12 &&& same_capture in
        let capture = any (List.init 64 (fun a -> rook.(a) &&& bk'.(a))) &&&
          present 0 &&& captured 1 &&& at 1 12 0 in
        present 0 &&& km &&& (no_capture ||| capture)
    in
    let current,_ = valid 0 turn in
    let following,_ = valid 1 (if turn = King_rook.White then King_rook.Black else King_rook.White) in
    moves &&& current &&& following
  let vars board = List.init 19 (fun bit -> bit,board)
  let vars_next = VarsSet.from_list (vars 1)
  let to_next = VarsMap.from_list (List.init 19 (fun bit -> (bit,0),(bit,1)))
  let before relation target =
    remove_variables vars_next (relation &&& rename_variables to_next target)
  type result_counts = { winning : int; drawn : int }
  type counts = { white : result_counts; black : result_counts }
  type table = { white : B.t list; black : B.t list; counts : counts }
  let count_results valid winning =
    let winning_count = count (vars 0) winning in
    { winning = winning_count; drawn = count (vars 0) valid - winning_count }
  (* Les ensembles cumulés sont conservés uniquement pour les distances. *)
  let solve ~keep_layers () =
    let vw,_ = valid 0 King_rook.White and vb,check = valid 0 King_rook.Black in
    let tw = transition King_rook.White and tb = transition King_rook.Black in
    let has_black = before tb t in
    let initial = vb &&& check &&& not' has_black in
    let rec loop white black whites blacks =
      let white' = white ||| (vw &&& before tw black) in
      let black' = black ||| (vb &&& has_black &&& not' (before tb (not' white'))) in
      if equals white white' && equals black black' then
        let counts = {white = count_results vw white; black = count_results vb black} in
        counts, List.rev whites, List.rev blacks
      else if keep_layers then loop white' black' (white'::whites) (black'::blacks)
      else loop white' black' [] []
    in loop f initial (if keep_layers then [f] else []) (if keep_layers then [initial] else [])
  let build () =
    let counts, white, black = solve ~keep_layers:true () in
    {white; black; counts}
  let counts table = table.counts
  let count_only () = let counts, _, _ = solve ~keep_layers:false () in counts
  let assignment p (bit,board) =
    if board <> 0 then invalid_arg "état suivant";
    let value = if bit < 6 then p.King_rook.white_king else if bit < 12 then p.black_king
      else if bit < 18 then Option.value p.rook ~default:0 else if p.rook = None then 1 else 0 in
    if bit = 18 then value = 1 else value land (1 lsl (bit mod 6)) <> 0
  let outcome table p =
    if not (King_rook.valid p) then invalid_arg "Position illégale";
    let layers = match p.turn with King_rook.White -> table.white | King_rook.Black -> table.black in
    let rec find i = function
      | [] -> King_rook.Draw
      | layer::rest -> if fetch (assignment p) layer then
          King_rook.Mate_in (if p.turn = King_rook.White then 2*i-1 else 2*i)
        else find (i+1) rest in
    find 0 layers

  let best_moves table p =
    let candidates = King_rook.moves p in
    match outcome table p with
    | King_rook.Mate_in 0 -> []
    | King_rook.Mate_in n -> List.filter (fun m -> outcome table m.King_rook.position = King_rook.Mate_in (n-1)) candidates
    | King_rook.Draw -> List.filter (fun m -> outcome table m.King_rook.position = King_rook.Draw) candidates
  let principal_variation table p =
    let rec loop visited p acc =
      if List.mem p visited then List.rev acc, true else
      match best_moves table p with
      | [] -> List.rev acc, false
      | m::_ -> loop (p::visited) m.King_rook.position (m::acc)
    in loop [] p []
end
