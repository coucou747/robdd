
let xml_escape text =
 let buffer=Buffer.create(String.length text) in
 String.iter(function
   | '&'->Buffer.add_string buffer "&amp;" | '<'->Buffer.add_string buffer "&lt;"
   | '>'->Buffer.add_string buffer "&gt;" | '"'->Buffer.add_string buffer "&quot;"
   | '\''->Buffer.add_string buffer "&apos;" | c->Buffer.add_char buffer c) text;
 Buffer.contents buffer

let write_component_pnml filename (net:Petri.t) =
 let ch=open_out_bin filename in
 Fun.protect ~finally:(fun()->close_out_noerr ch) (fun()->
   output_string ch "<pnml xmlns=\"http://www.pnml.org/version-2009/grammar/pnml\"><net id=\"request-component\" type=\"http://www.pnml.org/version-2009/grammar/ptnet\"><page id=\"page\">";
   Array.iter(fun (place:Petri.place)->
     Printf.fprintf ch "<place id=\"%s\">" (xml_escape place.id);
     if not(Z.equal place.initial Z.zero) then
       Printf.fprintf ch "<initialMarking><text>%s</text></initialMarking>" (Z.to_string place.initial);
     output_string ch "</place>")net.places;
   Array.iter(fun (transition:Petri.transition)->Printf.fprintf ch "<transition id=\"%s\"/>" (xml_escape transition.id))net.transitions;
   let arc=ref 0 in
   let write_arc source target weight=
     let id= !arc in incr arc;
     Printf.fprintf ch "<arc id=\"a%d\" source=\"%s\" target=\"%s\"" id (xml_escape source) (xml_escape target);
     if not(Z.equal weight Z.one) then Printf.fprintf ch "><inscription><text>%s</text></inscription></arc>" (Z.to_string weight)
     else output_string ch "/>" in
   Array.iter(fun (transition:Petri.transition)->
     List.iter(fun (place,weight)->write_arc net.places.(place).id transition.id weight)transition.pre;
     List.iter(fun (place,weight)->write_arc transition.id net.places.(place).id weight)transition.post)net.transitions;
   output_string ch "</page></net></pnml>")

let xml_element ch tag body =
 Printf.fprintf ch "<%s>" tag;
 body();
 Printf.fprintf ch "</%s>" tag

let xml_value ch tag value =
 xml_element ch tag (fun()->output_string ch (xml_escape value))

let rec write_request_integer ch term =
 let operand=write_request_integer ch in
 let terms tag xs=xml_element ch tag (fun()->List.iter operand xs) in
 match term with
 | Property.Constant value->xml_value ch "integer-constant" (Z.to_string value)
 | Property.Tokens places->
   xml_element ch "tokens-count" (fun()->List.iter (xml_value ch "place") places)
 | Property.Sum xs->terms "integer-sum" xs
 | Property.Product xs->terms "integer-product" xs
 | Property.Difference(left,right)->terms "integer-difference" [left;right]

let rec write_request_formula ch formula =
 let operand=write_request_formula ch in
 let compound tag xs=xml_element ch tag (fun()->List.iter operand xs) in
 let quantified quantifier operator formula =
   xml_element ch quantifier (fun()->compound operator [formula]) in
 let until quantifier before reach =
   xml_element ch quantifier (fun()->xml_element ch "until" (fun()->
     compound "before" [before];compound "reach" [reach])) in
 match formula with
 | Property.True->output_string ch "<true/>"
 | Property.False->output_string ch "<false/>"
 | Property.Deadlock->output_string ch "<deadlock/>"
 | Property.Fireable ids->
   xml_element ch "is-fireable" (fun()->List.iter (xml_value ch "transition") ids)
 | Property.Le(left,right)->xml_element ch "integer-le" (fun()->
   write_request_integer ch left;write_request_integer ch right)
 | Property.Neg f->compound "negation" [f]
 | Property.And fs->compound "conjunction" fs
 | Property.Or fs->compound "disjunction" fs
 | Property.EX f->quantified "exists-path" "next" f
 | Property.AX f->quantified "all-paths" "next" f
 | Property.EF f->quantified "exists-path" "finally" f
 | Property.AF f->quantified "all-paths" "finally" f
 | Property.EG f->quantified "exists-path" "globally" f
 | Property.AG f->quantified "all-paths" "globally" f
 | Property.EU(before,reach)->until "exists-path" before reach
 | Property.AU(before,reach)->until "all-paths" before reach

let write_request_properties path properties =
   let ch=open_out path in
   Fun.protect ~finally:(fun()->close_out ch)(fun()->
     output_string ch "<property-set>";
     List.iter(fun (property:Property.t)->
       xml_element ch "property" (fun()->
         xml_value ch "id" property.id;
         xml_element ch "formula" (fun()->write_request_formula ch property.formula)))properties;
     output_string ch "</property-set>")

let with_request_properties properties run =
 let path=Filename.temp_file "mcc-request-properties" ".xml" in
 Fun.protect ~finally:(fun()->Sys.remove path)(fun()->
   write_request_properties path properties;
   run path)

