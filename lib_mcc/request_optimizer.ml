open Request_ast

let rec simplify_integer (input : linear_expr) : linear_expr = match input with
  | Request_ast.Constant_int _ as value -> value
  | Request_ast.Tokens _ as value -> value
  | Request_ast.Scale (coefficient, expression) ->
    let expression=simplify_integer expression in
    if Z.equal coefficient Z.zero then Constant_int Z.zero
    else (match expression with
      | Request_ast.Constant_int n -> Request_ast.Constant_int (Z.mul coefficient n)
      | Request_ast.Scale (other, nested) -> Request_ast.Scale (Z.mul coefficient other, nested)
      | _ -> Request_ast.Scale (coefficient,expression))
  | Request_ast.Add expressions ->
    let expressions=List.concat_map (function Request_ast.Add xs->xs | x->[x])
      (List.map simplify_integer expressions) in
    let constant,others=List.fold_left (fun (constant,others) -> function
      | Request_ast.Constant_int n -> Z.add constant n,others
      | expression -> constant,expression::others) (Z.zero,[]) expressions in
    let others=List.rev others in
    let expressions=(if Z.equal constant Z.zero then others else Request_ast.Constant_int constant::others) in
    (match expressions with []->Request_ast.Constant_int Z.zero | [x]->x | _->Request_ast.Add expressions)

let rec simplify : type a. a request -> a request = function
  | Product requests ->
    let requests=List.concat_map (function Product xs->xs | x->[x]) (List.map simplify requests) in
    let constants,others=List.fold_left (fun (n,others) -> function
      | Constant_int_request value -> Z.mul n value,others
      | request -> n,request::others) (Z.one,[]) requests in
    if Z.equal constants Z.zero then Constant_int_request Z.zero else
    let others=List.rev others in
    let requests=(if Z.equal constants Z.one then others else Constant_int_request constants::others) in
    (match requests with []->Constant_int_request Z.one | [x]->x | _->Product requests)
  | Sum requests ->
    let requests=List.concat_map (function Sum xs->xs | x->[x]) (List.map simplify requests) in
    let constant,others=List.fold_left (fun (n,others) -> function
      | Constant_int_request value -> Z.add n value,others
      | request -> n,request::others) (Z.zero,[]) requests in
    let others=List.rev others in
    let requests=(if Z.equal constant Z.zero then others else Constant_int_request constant::others) in
    (match requests with []->Constant_int_request Z.zero | [x]->x | _->Sum requests)
  | All requests ->
    let requests=List.concat_map (function All xs->xs | x->[x]) (List.map simplify requests) in
    if List.exists (function Constant_bool_request false->true | _->false) requests
    then Constant_bool_request false else
    let requests=List.filter (function Constant_bool_request true->false | _->true) requests in
    (match requests with []->Constant_bool_request true | [x]->x | _->All requests)
  | Any requests ->
    let requests=List.concat_map (function Any xs->xs | x->[x]) (List.map simplify requests) in
    if List.exists (function Constant_bool_request true->true | _->false) requests
    then Constant_bool_request true else
    let requests=List.filter (function Constant_bool_request false->false | _->true) requests in
    (match requests with []->Constant_bool_request false | [x]->x | _->Any requests)
  | Compare (comparison,left,right) ->
    let left=simplify left and right=simplify right in
    (match left,right with
     | Constant_int_request a,Constant_int_request b ->
       let value=match comparison with
         | Eq->Z.equal a b | Ne->not(Z.equal a b) | Lt->Z.lt a b
         | Le->Z.leq a b | Gt->Z.gt a b | Ge->Z.geq a b in
       Constant_bool_request value
     | _ -> Compare(comparison,left,right))
  | Maximum (p,e) -> Maximum(p,simplify_integer e)
  | Minimum (p,e) -> Minimum(p,simplify_integer e)
  | State_count _ as request -> request
  | Deadlock_count _ as request -> request
  | Transition_count _ as request -> request
  | EF _ as request -> request
  | AG _ as request -> request
  | CTL _ as request -> request
  | LTL _ as request -> request
  | Constant_int_request _ as request -> request
  | Constant_bool_request _ as request -> request
