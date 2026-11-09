external count67_false_table : unit -> int = "caml_test_count67_false_table"
external count68_false_table : unit -> int = "caml_test_count68_false_table"

module type Count_probe = sig
  val count_false_table : unit -> int
end

module Check (Probe : Count_probe) = struct
  let run () = Probe.count_false_table ()
end

module C67 = Check (struct let count_false_table = count67_false_table end)
module C68 = Check (struct let count_false_table = count68_false_table end)

let check name count =
  let actual = count () in
  if actual <> 127 then
    Some (Printf.sprintf "%s: attendu 127, obtenu %d" name actual)
  else None

let failures = [
  check "C68" C68.run;
  check "C67" C67.run;
] |> List.filter_map Fun.id

let () =
  match failures with
  | [] -> ()
  | failures -> failwith (String.concat "; " failures)
