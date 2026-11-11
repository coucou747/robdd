module Make (B : Robdds.Intf.S) = struct
  open B
  type evidence = { winning_move : B.t; escaping_move : B.t }
  type values = { winning : B.t; losing : B.t }
  let escaping ~before ~valid ~winning = before (valid &&& not' winning)
  let of_target ~before ~valid ~winning ~losing =
    {winning_move=before losing;escaping_move=escaping ~before ~valid ~winning}
  let union branches =
    let any = function [] -> f | xs -> disj xs in
    {winning_move=any (List.map (fun b -> b.winning_move) branches);
     escaping_move=any (List.map (fun b -> b.escaping_move) branches)}
  let advance ~winning_domain ~losing_domain previous incoming =
    {winning=previous.winning ||| (winning_domain &&& incoming.winning_move);
     losing=previous.losing ||| (losing_domain &&& not' incoming.escaping_move)}
end
