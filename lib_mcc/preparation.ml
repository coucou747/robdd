(* No BDD allocation: certify the layout before applying the native capacity. *)
let inspect ?(check=(fun()->())) net config =
 if config.Config.reduction<>"structural" then Status.fail Unsupported "preparation requires structural reduction";
 let r=Reduction.analyze ~check net config in
 let plan=Layout.make ~check net config r in
 let relation_plan=Layout.make ~check net {config with representation="relation"}r in
 let details=match Reduction.to_json ~required:plan.required ~capacity:(Config.variable_capacity config) net r with `Assoc fields->fields | _->assert false in
 let details=List.remove_assoc "admissible" details in
 let fits=Config.fits config plan.required in
 `Assoc(("relation_layout",Layout.to_json relation_plan)::("layout",Layout.to_json plan)::("admissible",`Bool fits)::("status",`String(if fits then "PREPARED" else "UNSUPPORTED"))::details)
let layouts ?(check=(fun()->())) net config =
 let one encoding =
   try
    if encoding="nupn" then begin
      if config.Config.temporaries="shared" then Status.fail Unsupported "shared temporaries require binary or one-hot encoding";
      if not(Z.equal config.Config.bound Z.one) then Status.fail Unsupported "NUPN encoding requires bound 1";
      let groups=Nupn.groups ~check ~certificate:true net in
      let count=List.fold_left(fun n g->Z.add n (Z.of_int(2*max 1(Z.numbits(Z.of_int(Array.length g))))))Z.zero groups in
      let fits=Config.fits config count in
      `Assoc["status",`String(if fits then "PREPARED" else "UNSUPPORTED");"variables_after",`String(Z.to_string count);"admissible",`Bool fits]
    end else inspect ~check net {config with encoding}
   with Status.Error(status,message)->
     let fields=["status",`String(Status.to_string status);"message",`String message] in
     `Assoc(if status=Status.Unsupported || status=Status.Invalid_input then ("admissible",`Bool false)::fields else fields) in
 `Assoc(List.map(fun encoding->encoding,one encoding)["binary";"one-hot";"nupn"])
