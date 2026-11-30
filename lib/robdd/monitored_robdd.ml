module Make (B:Intf.S) = struct
  include B
  type stat = { operation:string; calls:int64; seconds:float }
  let names=[|"AND";"OR";"AndExists";"conj";"disj";"not";
    "asserttrue";"assertfalse";"assertvar";"equal_var";"equals";"fetch";
    "count";"count_nodes";"iter";"rename_variables";"polarity_flip";"remove_variables";"swap_adjacent";"count_exact";"AndExistsFlip"|]
  let calls=Array.make (Array.length names) 0L
  let seconds=Array.make (Array.length names) 0.
  let reset () = Array.fill calls 0 (Array.length calls) 0L; Array.fill seconds 0 (Array.length seconds) 0.
  let measure index fn =
    let started=Unix.gettimeofday () in
    let record () =
      calls.(index)<-Int64.succ calls.(index);
      seconds.(index)<-seconds.(index)+.max 0. (Unix.gettimeofday ()-.started) in
    match fn () with
    | value -> record (); value
    | exception exn ->
        let backtrace=Printexc.get_raw_backtrace () in
        record (); Printexc.raise_with_backtrace exn backtrace
  let snapshot () =
    Array.to_list (Array.mapi (fun i operation -> {operation;calls=calls.(i);seconds=seconds.(i)}) names)
    |> List.filter (fun row -> row.calls<>0L)
    |> List.sort (fun a b -> let c=Float.compare b.seconds a.seconds in
      if c<>0 then c else String.compare a.operation b.operation)
  let (&&&) a b=measure 0 (fun () -> B.(&&&) a b)
  let (|||) a b=measure 1 (fun () -> B.(|||) a b)
  let and_exists vars a b=measure 2 (fun () -> B.and_exists vars a b)
  let conj values=measure 3 (fun () -> B.conj values)
  let disj values=measure 4 (fun () -> B.disj values)
  let not' a=measure 5 (fun () -> B.not' a)
  let asserttrue v=measure 6 (fun () -> B.asserttrue v)
  let assertfalse v=measure 7 (fun () -> B.assertfalse v)
  let assertvar v b=measure 8 (fun () -> B.assertvar v b)
  let equal_var a b=measure 9 (fun () -> B.equal_var a b)
  let equals a b=measure 10 (fun () -> B.equals a b)
  let fetch get a=measure 11 (fun () -> B.fetch get a)
  let count vars a=measure 12 (fun () -> B.count vars a)
  let count_nodes a=measure 13 (fun () -> B.count_nodes a)
  let iter fn vars a=measure 14 (fun () -> B.iter fn vars a)
  let rename_variables vars a=measure 15 (fun () -> B.rename_variables vars a)
  let polarity_flip vars a=measure 16 (fun () -> B.polarity_flip vars a)
  let remove_variables vars a=measure 17 (fun () -> B.remove_variables vars a)
  let swap_adjacent vars a=measure 18 (fun () -> B.swap_adjacent vars a)
  let count_exact vars a=measure 19 (fun () -> B.count_exact vars a)
  let and_exists_flip vars map a b=measure 20 (fun () -> B.and_exists_flip vars map a b)
end
