let rec (--) a b = if a>b then [] else a :: ((a+1)--b)
module Make(Encoding:Encoding.S)(F:Robdds.Intf.S with type var=Case.t) = struct
 module E=Encoding.Make(F)
 let create_with_tables ?(board=0) ~col_tables gravity sx sy aligned =
  if Encoding.requires_gravity && not gravity then invalid_arg "Bock nécessite --gravity";
  let open F in
  let allx=0--(sx-1) and ally=0--(sy-1) in
  let allcases=List.concat (List.map (fun x -> List.map (fun y -> x,y) ally) allx) in
  let whites=Array.init sx (fun x -> Array.init sy (E.piece sx sy board true x))
  and blacks=Array.init sx (fun x -> Array.init sy (E.piece sx sy board false x)) in
  let coherent board =
    E.domain sx sy board &&&
    (if not gravity then t else conj (t :: List.concat (List.map (fun x ->
      List.map (fun y -> not' (E.occupied sx sy board x (y+1)) ||| E.occupied sx sy board x y)
        (0--(sy-2))) allx))) in
  let coherent0=coherent board in
  let start_aligned_y = 0 -- (sy - aligned) in
  let start_aligned_x = 0 -- (sx - aligned) in
  let won_horizontal color =
    let aligned_x = List.map (fun start_x ->
      start_x -- (start_x + aligned - 1)) start_aligned_x in
    List.map (fun y -> List.map (fun lix ->
      conj (List.map (fun x -> color.(x).(y)) lix)) aligned_x) ally |> List.flatten in
  let won_vertical color =
    let aligned_y = List.map (fun start_y ->
      start_y -- (start_y + aligned - 1)) start_aligned_y in
    List.map (fun x -> List.map (fun liy ->
      conj (List.map (fun y -> color.(x).(y)) liy)) aligned_y) allx |> List.flatten in
  let won_diag1 color =
    List.map (fun x ->
      List.map (fun y ->
        conj (List.map (fun d -> color.(x + d).(y + d)) (0 -- (aligned - 1)))
               ) start_aligned_y
             ) start_aligned_x |> List.flatten in
  let won_diag2 color =
    List.map (fun x ->
      List.map (fun y ->
        conj (List.map (fun d -> color.(x + d).(y + aligned - 1 - d)) (0 -- (aligned - 1)))
               ) start_aligned_y
             ) start_aligned_x |> List.flatten in
  let won color = coherent0 &&& disj ( List.flatten
      [ won_horizontal color; won_vertical color; won_diag1 color; won_diag2 color]) in
  let prop_full = coherent0 &&& (List.map (fun (x, y) -> E.occupied sx sy board x y) allcases |> conj) in
  let won_whites0 = won whites in
  let won_blacks0 = won blacks in
  let won_whites = won_whites0 &&& not' won_blacks0 in
  let won_blacks = won_blacks0 &&& not' won_whites0 in
  let draw = coherent0 &&& prop_full &&& (not' (won_whites0 ||| won_blacks0)) in
  let ended = prop_full ||| won_whites ||| won_blacks in

  let transition_between after before color =
    let move (x,y) =
      not' (E.occupied sx sy before x y) &&&
      (if gravity && y>0 then E.occupied sx sy before x (y-1) else t) &&&
      E.place sx sy after before color x y in
    let domain=coherent after &&& coherent before in
    let groups=if col_tables then
      List.map (fun x -> List.map (fun y -> x,y) ally) allx else [allcases] in
    List.map (fun cells -> domain &&& disj (List.map move cells)) groups in
  coherent0,won_whites0,won_whites,won_blacks,draw,ended,transition_between

 let create gravity sx sy aligned =
   let coherent,won0,won,lost,draw,ended,transitions=
     create_with_tables ~col_tables:false gravity sx sy aligned in
   let transition after before color=match transitions after before color with
     | [relation] -> relation | _ -> assert false in
   coherent,won0,won,lost,draw,ended,transition
end
