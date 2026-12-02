(* Query-level language.  It intentionally describes MCC questions rather
   than symbolic operations; ROBDD and fixed-point algorithms remain behind
   the leaf executor. *)
type problem_id = Problem_graph.problem_id
type comparison = Eq | Ne | Lt | Le | Gt | Ge

type linear_expr =
  | Constant_int of Z.t
  | Tokens of string list
  | Add of linear_expr list
  | Scale of Z.t * linear_expr

type _ request =
  | State_count : problem_id -> Z.t request
  | Deadlock_count : problem_id -> Z.t request
  | Transition_count : problem_id -> Z.t request
  | Maximum : problem_id * linear_expr -> Z.t request
  | Minimum : problem_id * linear_expr -> Z.t request
  | EF : problem_id * Property.formula -> bool request
  | AG : problem_id * Property.formula -> bool request
  | CTL : problem_id * Property.formula -> bool request
  | LTL : problem_id * string -> bool request
  | Product : Z.t request list -> Z.t request
  | Sum : Z.t request list -> Z.t request
  | All : bool request list -> bool request
  | Any : bool request list -> bool request
  | Compare : comparison * Z.t request * Z.t request -> bool request
  | Constant_int_request : Z.t -> Z.t request
  | Constant_bool_request : bool -> bool request

type packed = Pack : int * 'a request * int list -> packed
type t = { by_key : (string, int) Hashtbl.t; mutable nodes_rev : packed list }

let create () = {by_key=Hashtbl.create 128;nodes_rev=[]}

let rec add : type a. t -> a request -> int = fun dag request ->
  let children = match request with
    | Product xs | Sum xs -> List.map (add dag) xs
    | All xs | Any xs -> List.map (add dag) xs
    | Compare (_,a,b) -> [add dag a;add dag b]
    | _ -> [] in
  let bytes = Marshal.to_string request [] in
  let key = bytes ^ Marshal.to_string children [] in
  match Hashtbl.find_opt dag.by_key key with
  | Some id -> id
  | None ->
    let id=Hashtbl.length dag.by_key in
    Hashtbl.add dag.by_key key id;
    dag.nodes_rev<-Pack(id,request,children)::dag.nodes_rev;
    id

let nodes dag = List.rev dag.nodes_rev
let size dag = Hashtbl.length dag.by_key

let fingerprint request = Marshal.to_string request []
