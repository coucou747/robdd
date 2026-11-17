type kind=PT | Colored | Unknown
type instance={id:string;edition:int;family:string;model_path:string;sha256:string;kind:kind;places:int;transitions:int;properties:Yojson.Safe.t list;metadata:Yojson.Safe.t list;provenance:Yojson.Safe.t}
let index ?(edition=2026) ()=Acquisition.command["index";"--edition";string_of_int edition]
let load ?(path="data_mcc/catalogue.json") () =
 let catalogue_path=path in
 let open Yojson.Safe.Util in
 try
  let json=Yojson.Safe.from_file catalogue_path in
  member "instances" json |> to_list |> List.map(fun row->
   let s name=member name row |> to_string and n name=member name row |> to_int in
   {id=s "id";edition=n "edition";family=s "family";model_path=s "model";sha256=s "sha256";
    kind=(match s "kind" with "pt"->PT | "colored"->Colored | _->Unknown);
    places=n "places";transitions=n "transitions";properties=member "properties" row |> to_list;
    metadata=(match member "metadata" row with `List xs->xs | _->[]);provenance=member "provenance" row})
 with Yojson.Json_error m | Sys_error m->Status.fail Invalid_input m
 | Type_error(m,_)->Status.fail Invalid_input ("invalid catalogue: "^m)
