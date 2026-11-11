module Make (B : Robdds.Intf.S) = struct
  open B
  let all = function [] -> t | xs -> conj xs
  let bit value digit = value land (1 lsl digit) <> 0
  let value variables n = all (List.mapi (fun digit var -> assertvar var (bit n digit)) variables)
  let equal left right = all (List.map2 equal_var left right)
  let decode get variables = List.fold_left (fun (digit,n) var ->
    digit+1, (if get var then n lor (1 lsl digit) else n)) (0,0) variables |> snd
  let bindings values =
    let values=VarsMap.from_list values in
    fun var -> Option.value (VarsMap.find_opt var values) ~default:false
  let less left right =
    let result,_=List.fold_left (fun (less,same) (a,b) ->
      let x=asserttrue a and y=asserttrue b in
      less ||| (same &&& not' x &&& y), same &&& not' ((x &&& not' y) ||| (not' x &&& y)))
      (f,t) (List.rev (List.combine left right)) in
    result
end
