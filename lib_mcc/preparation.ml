(* Estimate layouts and select their backends without allocating a BDD. *)
let backend_fields required =
 let backend=Config.backend required in
 ["admissible",`Bool true;"status",`String "PREPARED";
  "implementation",`String(Config.backend_name backend)]

let annotate_plan required = function
 | `Assoc fields->
   let selected=try backend_fields required with Status.Error(Status.Unsupported,message)->
     ["admissible",`Bool false;"status",`String "UNSUPPORTED";"message",`String message] in
   `Assoc(fields @ selected)
 | _->assert false

let inspect ?(check=(fun()->())) net config =
 let r=Layout.reduce ~check net config in
 let plan=Layout.make ~check net config r in
 let relation_plan=Layout.make ~check net {config with representation="relation"}r in
 let backend=Config.backend plan.required in
 let details=match Reduction.to_json ~required:plan.required ~capacity:(Config.variable_capacity backend) net r with
   | `Assoc fields->List.remove_assoc "admissible" fields
   | _->assert false in
 `Assoc(("relation_layout",annotate_plan relation_plan.required (Layout.to_json relation_plan))::
   ("layout",annotate_plan plan.required (Layout.to_json plan))::backend_fields plan.required @ details)

let layouts ?(check=(fun()->())) net config =
 let one encoding =
   let config={config with Config.encoding} in
   try
    Config.validate config;
    if encoding="nupn" || config.reduction="none" then begin
      let plan=Symbolic.prepare_legacy ~check net config in
      let required=Symbolic.legacy_required plan in
      `Assoc(("variables_after",`String(Z.to_string required))::backend_fields required)
    end else inspect ~check net config
   with Status.Error(status,message)->
     let fields=["status",`String(Status.to_string status);"message",`String message] in
     `Assoc(if status=Status.Unsupported || status=Status.Invalid_input then ("admissible",`Bool false)::fields else fields) in
 `Assoc(List.map(fun encoding->encoding,one encoding)["binary";"one-hot";"nupn"])
