(* A deterministic, sequential DAG order.  Consumers with several unresolved
   properties win ties; costs are intentionally coarse until measurements are
   available. *)
open Request_ast

let estimate = function
  | Pack (_, (Constant_int_request _ | Constant_bool_request _), _) -> 0
  | Pack (_, (EF _ | AG _), _) -> 1
  | Pack (_, (CTL _ | LTL _), _) -> 3
  | Pack (_, (State_count _ | Deadlock_count _ | Transition_count _ | Maximum _ | Minimum _), _) -> 2
  | Pack (_, (Product _ | Sum _ | All _ | Any _ | Compare _), _) -> 0

let order dag =
  let nodes=nodes dag in
  let consumers=Hashtbl.create (List.length nodes) in
  List.iter (fun (Pack (_,_,dependencies)) ->
    List.iter(fun id->Hashtbl.replace consumers id (1+Option.value ~default:0 (Hashtbl.find_opt consumers id))) dependencies) nodes;
  let compare_priority left right =
    let c=Int.compare (estimate left) (estimate right) in
    if c<>0 then c else
    let id = function Pack(id,_,_)->id in
    let fanout=Int.compare (Option.value ~default:0 (Hashtbl.find_opt consumers (id right)))
      (Option.value ~default:0 (Hashtbl.find_opt consumers (id left))) in
    if fanout<>0 then fanout else Int.compare (id left) (id right) in
  let pending=Hashtbl.create(List.length nodes) in
  List.iter(fun (Pack(id,_,_ ) as node)->Hashtbl.add pending id node)nodes;
  let completed=Hashtbl.create(List.length nodes) in
  let output=ref [] in
  while Hashtbl.length pending>0 do
    let ready=Hashtbl.to_seq_values pending |> List.of_seq
      |> List.filter(fun (Pack(_,_,dependencies)) ->
          List.for_all(fun dependency->Hashtbl.mem completed dependency)dependencies) in
    if ready=[] then invalid_arg "Request_scheduler.order: cyclic request DAG";
    let selected=List.hd(List.sort compare_priority ready) in
    let Pack(id,_,_)=selected in
    Hashtbl.remove pending id;
    Hashtbl.add completed id ();
    output:=selected::!output
  done;
  List.rev !output

let release_after dag =
  let consumers=Hashtbl.create (size dag) in
  List.iter (fun (Pack (_,_,dependencies)) ->
    List.iter(fun id->Hashtbl.replace consumers id (1+Option.value ~default:0 (Hashtbl.find_opt consumers id))) dependencies)
    (nodes dag);
  consumers
