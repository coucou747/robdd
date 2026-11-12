module Make (B : Robdds.Intf.S) = struct
  open B
  type t = { remove_source : VarsSet.t; remove_target : VarsSet.t;
             to_next : var VarsMap.t; to_current : var VarsMap.t }
  let create ~source ~target ~target_next =
    let remove_source=VarsSet.from_list source and remove_target=VarsSet.from_list target_next in
    let unique xs=VarsSet.cardinal (VarsSet.from_list xs)=List.length xs in
    if not (unique source && unique target && unique target_next) then invalid_arg "variables répétées dans un espace";
    if not (VarsSet.is_empty (VarsSet.inter remove_source remove_target)) then
      invalid_arg "variables source et cible non disjointes";
    let mapping=List.combine target target_next in
    {remove_source;remove_target;to_next=VarsMap.from_list mapping;
     to_current=VarsMap.from_list (List.map (fun (a,b) -> b,a) mapping)}
  let any = function [] -> f | xs -> disj xs
  let singleton variables assignment = match variables with
    | [] -> t | vars -> conj (List.map (fun v -> assertvar v (assignment v)) vars)
  (* Placer l'ensemble cible dans la copie Next puis éliminer cette copie :
     la préimage ne conserve que les variables source. *)
  let before space relation target =
    and_exists space.remove_target relation (rename_variables space.to_next target)
  let before_any space relations target = any (List.map (fun relation -> before space relation target) relations)
  (* La projection inverse élimine la source, puis ramène les destinations
     dans leurs variables courantes pour les compter ou les décoder. *)
  let after_any ?(target=t) space relations source =
    let target=rename_variables space.to_next target in
    let domain = source &&& target in
    let states=any (List.map (fun relation ->
      and_exists space.remove_source relation domain) relations) in
    rename_variables space.to_current states
  let after ?target space relation source = after_any ?target space [relation] source
end
