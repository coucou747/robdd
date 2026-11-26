type t = E of string * string * (((string * string) * string) list) * t list | D of string
let tag = function E(_,n,_,_)->n | D _->"#text"
let children = function E(_,_,_,c)->c | D _->[]
let elements n = List.filter (function E _->true | _->false) (children n)
let named name n = List.filter (fun n->tag n=name) (elements n)
let attr name = function E(_,_,a,_)->(match List.assoc_opt ("",name) a with Some x->x | None->Status.fail Invalid_input ("missing attribute "^name)) | _->Status.fail Invalid_input "expected element"
let rec text = function D s->s | E(_,_,_,c)->String.concat "" (List.map text c)
let text n = String.trim (text n)
let one name n = match named name n with [x]->x | _->Status.fail Invalid_input ("expected one "^name)
let optional name n = match named name n with []->None | [x]->Some x | _->Status.fail Invalid_input ("duplicate "^name)
let load ?on_start ?keep_child path =
  let ch=open_in_bin path in
  Fun.protect ~finally:(fun()->close_in ch) (fun()->
    let input=Xmlm.make_input ~strip:true (`Channel ch) in
    let rec node ancestors opaque = match Xmlm.input input with
    | `Dtd None -> node ancestors opaque
    | `Dtd (Some _) -> Status.fail Unsupported "XML DTD is not supported"
    | `Data s -> D s
    | `El_end -> Status.fail Invalid_input "unexpected XML end"
    | `El_start ((ns,name),attrs) ->
      if not opaque && ns<>"" && ns<>"http://www.pnml.org/version-2009/grammar/pnml" && ns<>"http://www.pnml.org/version-2009/grammar/ptnet" && ns<>"http://mcc.lip6.fr/" then
        Status.fail Unsupported ("XML namespace: "^ns);
      Option.iter (fun visit->visit ancestors name attrs) on_start;
      let parents=name::ancestors in
      let rec body acc=match Xmlm.peek input with
        | `El_end -> ignore(Xmlm.input input); List.rev acc
        | _ ->
          let child=node parents (opaque || name="toolspecific") in
          let retain=match keep_child with None->true | Some keep->keep parents child in
          body (if retain then child::acc else acc) in
      E(ns,name,attrs,body []) in
    try let root=node [] false in
      if not (Xmlm.eoi input) then Status.fail Invalid_input "multiple XML documents";
      root
    with Xmlm.Error(_,e)->Status.fail Invalid_input (Xmlm.error_message e))
