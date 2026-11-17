type t = { exam:string; strategy:string; relation:string; encoding:string; order:string; group:int; bound:Z.t; workers:int; timeout:float; memory:string }
let defaults={exam="StateSpace";strategy="bfs-frontier";relation="local";encoding="binary";order="pnml";group=8;bound=Z.one;workers=4;timeout=30.;memory="16GiB"}
let apply c k v =
  try match k with
  | "relation"->{c with relation=v}
  | "exam"->{c with exam=v} | "strategy"->{c with strategy=v} | "encoding"->{c with encoding=v}
  | "order"->{c with order=v} | "group"->{c with group=int_of_string v} | "bound"->{c with bound=Z.of_string v}
  | "workers"->{c with workers=int_of_string v} | "timeout"->{c with timeout=float_of_string v}
  | "memory"->{c with memory=v} | _->Status.fail Invalid_input ("unknown option "^k)
  with Invalid_argument _ | Failure _ ->Status.fail Invalid_input ("invalid option "^k)
let scalar = function `String s->s | `Float f->if abs_float f>9007199254740992. then Status.fail Invalid_input "quote large exact YAML integers" else Printf.sprintf "%.17g" f | _->Status.fail Invalid_input "configuration scalar required"
let load ?model ?properties path exam c =
  let ch=open_in_bin path in
  let text=Fun.protect ~finally:(fun()->close_in ch) (fun()->really_input_string ch (in_channel_length ch)) in
  let yaml=match Yaml.of_string text with Ok v->v | Error (`Msg m)->Status.fail Invalid_input m in
  let assoc = function `O a->a | _->Status.fail Invalid_input "expected YAML mapping" in
  let fields=assoc yaml in
  let fields=match List.assoc_opt "exams" fields with
    | None->fields
    | Some es->(match List.assoc_opt exam (assoc es) with
      | None->Status.fail Invalid_input ("missing configuration exam "^exam)
      | Some section->
        let section=assoc section in
        let verify key file = match List.assoc_opt key section,file with
          | Some (`String digest),Some path when digest<>Hash.sha path->Status.fail Invalid_input ("configuration digest mismatch: "^key)
          | Some (`String _),None->Status.fail Invalid_input ("configuration requires "^key)
          | _->() in
        verify "model_sha256" model; verify "properties_sha256" properties;
        match List.assoc_opt "options" section with
        | Some (`O a)->a | _->Status.fail Invalid_input "exam has no measured options") in
  List.fold_left (fun c (k,v)->apply c k (scalar v)) c fields
let memory_bytes text =
  let suffixes=["GiB",Z.shift_left Z.one 30;"MiB",Z.shift_left Z.one 20;"KiB",Z.shift_left Z.one 10] in
  let value=try
    match List.find_opt(fun (suffix,_)->String.ends_with ~suffix text) suffixes with
    | None->Z.of_string text
    | Some(suffix,mult)->Z.mul (Z.of_string(String.sub text 0 (String.length text-String.length suffix))) mult
    with _->Status.fail Invalid_input "invalid memory size" in
  if Z.sign value<=0 || not(Z.fits_int value) then Status.fail Invalid_input "memory size out of range";
  Z.to_int value
let validate c =
  ignore(memory_bytes c.memory);
  if c.workers<1 || c.workers>256 || c.group<1 || c.timeout<=0. || not(Float.is_finite c.timeout) || Z.sign c.bound<0 then Status.fail Invalid_input "invalid solver limits";
  if not(List.mem c.relation ["local";"partitioned";"global"]) || c.strategy="saturation" && c.relation="global" then Status.fail Unsupported "incompatible relation strategy";
  if not(List.mem c.strategy ["explicit";"bfs-reached";"bfs-frontier";"saturation"]) then Status.fail Unsupported ("strategy "^c.strategy);
  if not(List.mem c.encoding ["binary";"one-hot";"nupn"]) then Status.fail Unsupported ("encoding "^c.encoding);
  if not(List.mem c.order ["pnml";"interaction";"nupn";"leaf-6";"hybrid"]) then Status.fail Unsupported ("order "^c.order)
let to_json c = `Assoc ["exam",`String c.exam;"strategy",`String c.strategy;"relation",`String c.relation;"encoding",`String c.encoding;"order",`String c.order;"group",`Int c.group;"bound",`String(Z.to_string c.bound);"workers",`Int c.workers;"timeout",`Float c.timeout;"memory",`String c.memory]

let yaml_json path =
 let ch=open_in_bin path in
 let text=Fun.protect ~finally:(fun()->close_in ch) (fun()->really_input_string ch (in_channel_length ch)) in
 let rec convert = function
 | `Null->`Null | `Bool b->`Bool b | `Float f->`Float f | `String s->`String s
 | `A xs->`List(List.map convert xs) | `O xs->`Assoc(List.map(fun (k,v)->k,convert v)xs) in
 match Yaml.of_string text with Ok value->convert value | Error (`Msg m)->Status.fail Invalid_input m
