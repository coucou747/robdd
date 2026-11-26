(* Connected components of the read/write supports. Empty supports are
   kept apart from the components that carry state. *)
let labels ~check ~vertices supports =
  let parent=Array.init vertices Fun.id in
  let sizes=Array.make vertices 1 in
  let rec root v =
    if parent.(v)=v then v else begin
      let representative=root parent.(v) in
      parent.(v)<-representative;
      representative
    end in
  let join a b =
    let a=root a and b=root b in
    if a<>b then begin
      let a,b=if sizes.(a)>=sizes.(b) then a,b else b,a in
      parent.(b)<-a;
      sizes.(a)<-sizes.(a)+sizes.(b)
    end in
  Array.iter(fun support->
    check();
    match support with []->() | first::rest->List.iter(join first)rest
  )supports;
  Array.map(function []-> -1 | first::_->root first)supports
