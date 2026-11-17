(* No BDD allocation: certify the layout before applying the native capacity. *)
let inspect ?(check=(fun()->())) net config =
 if config.Config.reduction<>"structural" then Status.fail Unsupported "preparation requires structural reduction";
 let r=Reduction.analyze ~check net config in
 let plan=Layout.make ~check net config r in
 let relation_plan=Layout.make ~check net {config with representation="relation"}r in
 let details=match Reduction.to_json ~required:plan.required net r with `Assoc fields->fields | _->assert false in
 let details=List.remove_assoc "admissible" details in
 `Assoc(("relation_layout",Layout.to_json relation_plan)::("layout",Layout.to_json plan)::("admissible",`Bool(Z.leq plan.required(Z.of_int 256)))::("status",`String(if Z.leq plan.required (Z.of_int 256) then "PREPARED" else "UNSUPPORTED"))::details)
let layouts ?(check=(fun()->())) net config =
 let one encoding =
   try
    if encoding="nupn" then begin
      if not(Z.equal config.Config.bound Z.one) then Status.fail Unsupported "NUPN encoding requires bound 1";
      let groups=Nupn.groups ~certificate:true net in
      let count=List.fold_left(fun n g->n+2*max 1(Z.numbits(Z.of_int(Array.length g))))0 groups in
      `Assoc["status",`String(if count<=256 then "PREPARED" else "UNSUPPORTED");"variables_after",`String(string_of_int count);"admissible",`Bool(count<=256)]
    end else inspect ~check net {config with encoding}
   with Status.Error(status,message)->
     let fields=["status",`String(Status.to_string status);"message",`String message] in
     `Assoc(if status=Status.Unsupported || status=Status.Invalid_input then ("admissible",`Bool false)::fields else fields) in
 `Assoc(List.map(fun encoding->encoding,one encoding)["binary";"one-hot";"nupn"])
