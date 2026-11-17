(* Oracle explicite indépendant pour les finales de quatre pièces sur 3 × 3.
   Il ne réutilise ni les transitions ROBDD ni leur point fixe. *)
module E=Chess.Endgames
module M=Chess.Material_endgames
open E
module C=struct let max_pieces=4 let squares=List.init 9 (fun s -> s mod 3,s/3) end
module V=M.Variables(C)
module B=Robdds.C68.Make(V)
module G=M.Make(B)(C)
let squares=List.map (fun (x,y) -> x+8*y) C.squares
let other=function White -> Black | Black -> White
let entries (p:M.position)=List.map2 (fun (c,k) s -> c,k,s) p.material p.placement
let attacks board piece a b=
  let ax,ay=a mod 8,a/8 and bx,by=b mod 8,b/8 in
  let dx=abs (ax-bx) and dy=abs (ay-by) in
  if a=b then false else match piece with
  | King -> max dx dy=1
  | Knight -> dx*dy=2
  | Bishop | Rook | Queen ->
      let geometry=match piece with Bishop -> dx=dy | Rook -> dx=0 || dy=0 | _ -> dx=dy || dx=0 || dy=0 in
      let step x=if x=0 then 0 else if x>0 then 1 else -1 in
      let sx=step (bx-ax) and sy=step (by-ay) in
      geometry && List.for_all (fun i ->
        let s=(ax+i*sx)+8*(ay+i*sy) in not (List.exists (fun (_,_,sq) -> sq=s) board))
        (List.init (max dx dy-1) (fun i -> i+1))
  | Pawn -> assert false
let in_check (p:M.position) color=
  let board=entries p in
  let _,_,king=List.find (fun (c,k,_) -> c=color && k=King) board in
  List.exists (fun (c,k,s) -> c<>color && attacks board k s king) board
let valid p=not (in_check p (other p.M.turn))
let moves (p:M.position)=
  let board=entries p in
  List.concat_map (fun (color,kind,from_) -> if color<>p.turn then [] else
    List.filter_map (fun dest ->
      if List.exists (fun (c,k,s) -> s=dest && (c=color || k=King)) board ||
         not (attacks board kind from_ dest) then None else
      let board=List.filter_map (fun (c,k,s) ->
        if s=from_ then Some (c,k,dest) else if s=dest then None else Some (c,k,s)) board in
      let king c=let _,_,s=List.find (fun (d,k,_) -> c=d && k=King) board in s in
      let pieces=List.filter (fun (_,k,_) -> k<>King) board in
      let next=M.position ~white_king:(king White) ~black_king:(king Black)
          ~pieces ~turn:(other p.turn) () in
      if valid next then Some next else None) squares) board
let positions material=
  let rec place used = function
    | [] -> [List.rev used]
    | _::rest -> List.concat_map (fun sq ->
        if List.mem sq used then [] else place (sq::used) rest) squares in
  List.concat_map (fun placement ->
    let canonical=List.for_all Fun.id (List.mapi (fun i item ->
      i=0 || item<>List.nth material (i-1) || List.nth placement (i-1)<List.nth placement i) material) in
    if not canonical then [] else List.filter valid
      [{M.material=material;placement;turn=White;en_passant=None};{M.material=material;placement;turn=Black;en_passant=None}]) (place [] material)
let ()=
  let roots=[M.material ~bishops:1 ~knights:1 ();M.material ~rooks:2 ();
    M.normalize [White,King;Black,King;White,Rook;Black,Knight]] in
  let materials=M.closure roots in
  let states=List.concat_map positions materials |> Array.of_list in
  let ids=Hashtbl.create (Array.length states) in
  Array.iteri (fun i p -> Hashtbl.add ids p i) states;
  let edges=Array.map (fun p -> List.map (Hashtbl.find ids) (moves p)) states in
  let result=Array.mapi (fun i p -> if edges.(i)=[] && in_check p p.turn then M.Lose else M.Unknown) states in
  let changed=ref true in
  while !changed do
    changed:=false;
    Array.iteri (fun i children -> if result.(i)=M.Unknown then
      let value=if List.exists (fun j -> result.(j)=M.Lose) children then M.Win
        else if children<>[] && List.for_all (fun j -> result.(j)=M.Win) children then M.Lose else M.Unknown in
      if value<>M.Unknown then begin result.(i)<-value;changed:=true end) edges
  done;
  (* Horizons synchrones sur le graphe explicite complet : une capture vaut
     elle aussi un demi-coup, sans frontière artificielle entre matériels. *)
  let distances=Array.mapi (fun i _ -> if edges.(i)=[] && result.(i)=M.Lose then Some 0 else None) states in
  let remaining ()=Array.exists Fun.id (Array.mapi (fun i _ ->
    (result.(i)=M.Win || result.(i)=M.Lose) && distances.(i)=None) states) in
  let horizon=ref 0 in
  while remaining () do
    incr horizon;
    let previous=Array.copy distances in
    Array.iteri (fun i children -> if previous.(i)=None then begin
      let known j=Option.is_some previous.(j) in
      let reached=if result.(i)=M.Win then List.exists (fun j -> result.(j)=M.Lose && known j) children
        else result.(i)=M.Lose && children<>[] && List.for_all known children in
      if reached then distances.(i)<-Some !horizon
    end) edges
  done;
  List.iter (fun m ->
    let table=G.solve m in
    assert (table.distances=None);
    let decisive=Array.find_opt (fun (p:M.position) -> p.material=m &&
      let v=G.outcome table p in v=M.Win || v=M.Lose) states in
    Option.iter (fun p -> assert (try ignore (G.principal_variation table p);false
      with Invalid_argument _ -> true)) decisive) materials;
  (* Vérifier toutes les tables sans distances avant d'en enrichir une :
     l'enrichissement calcule aussi les distances de ses dépendances. *)
  List.iter (fun m ->
    let table=Option.get (G.lookup m) in
    let upgraded=G.solve ~distances:true m in
    assert (upgraded==table && Option.is_some table.distances)) materials;
  Array.iteri (fun i (p:M.position) ->
    let expected=if result.(i)=M.Unknown then M.Draw else result.(i) in
    let actual=G.outcome (Option.get (G.lookup p.material)) p in
    if actual<>expected then failwith (Printf.sprintf "oracle : position %d incorrecte" i);
    assert (G.distance (Option.get (G.lookup p.material)) p=distances.(i))) states;
  (* Vérifier l'extraction sur des positions décisives avec captures possibles. *)
  let checked=ref 0 in
  Array.iteri (fun i p -> if !checked<12 && Option.fold ~none:false ~some:((<) 0) distances.(i) then begin
    incr checked;
    let table=Option.get (G.lookup p.M.material) in
    let best=G.best_moves table p in
    assert (best<>[]);
    List.iter (fun next -> assert (G.distance (Option.get (G.lookup next.M.material)) next=
      Option.map (fun n -> n-1) distances.(i))) best;
    let line,repeated=G.principal_variation table p in
    assert (not repeated && List.length line=Option.get distances.(i))
  end) states
