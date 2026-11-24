type vector = Z.t array
type t = { basis : vector array; nonnegative : vector array; nonnegative_complete : bool }

let gcd_array a = Array.fold_left Z.gcd Z.zero a |> Z.abs
let lcm a b = if Z.equal a Z.zero || Z.equal b Z.zero then Z.zero else Z.div (Z.mul a b) (Z.gcd a b) |> Z.abs

let primitive qvector =
  let denominator = Array.fold_left (fun d q -> lcm d (Q.den q)) Z.one qvector in
  let values = Array.map (fun q -> Z.mul (Q.num q) (Z.div denominator (Q.den q))) qvector in
  let divisor = gcd_array values in
  let values = if Z.equal divisor Z.zero then values else Array.map (fun n -> Z.div n divisor) values in
  let first = Array.find_opt (fun n -> not (Z.equal n Z.zero)) values in
  match first with Some n when Z.sign n < 0 -> Array.map Z.neg values | _ -> values

let verify (inc : Incidence.t) v =
  Array.length v = (if Array.length inc.delta = 0 then Array.length inc.place_transitions else Array.length inc.delta.(0))
  && Array.for_all (fun row ->
    Z.equal (Array.fold_left (fun total (i, d) -> Z.add total (Z.mul v.(i) d)) Z.zero
      (Array.mapi (fun i d -> i, d) row)) Z.zero
  ) inc.delta

let basis (inc : Incidence.t) =
  let rows = Array.length inc.delta in
  let cols = Array.length inc.place_transitions in
  let a = Array.init rows (fun r -> Array.map Q.of_bigint inc.delta.(r)) in
  let pivot_cols = ref [] and rank = ref 0 in
  for col = 0 to cols - 1 do
    let pivot = ref None in
    for row = !rank to rows - 1 do
      if !pivot = None && not (Q.equal a.(row).(col) Q.zero) then pivot := Some row
    done;
    match !pivot with
    | None -> ()
    | Some p ->
      let swap = a.(!rank) in a.(!rank) <- a.(p); a.(p) <- swap;
      let divisor = a.(!rank).(col) in
      for j = col to cols - 1 do a.(!rank).(j) <- Q.div a.(!rank).(j) divisor done;
      for row = 0 to rows - 1 do
        if row <> !rank then begin
          let factor = a.(row).(col) in
          if not (Q.equal factor Q.zero) then
            for j = col to cols - 1 do a.(row).(j) <- Q.sub a.(row).(j) (Q.mul factor a.(!rank).(j)) done
        end
      done;
      pivot_cols := col :: !pivot_cols;
      incr rank
  done;
  let pivots = List.rev !pivot_cols in
  let free = List.init cols Fun.id |> List.filter (fun c -> not (List.mem c pivots)) in
  Array.of_list (List.map (fun f ->
    let q = Array.make cols Q.zero in
    q.(f) <- Q.one;
    List.iteri (fun row c -> q.(c) <- Q.neg a.(row).(f)) pivots;
    let vector = primitive q in
    if not (verify inc vector) then failwith "internal error: invalid P-invariant basis vector";
    vector
  ) free)

let nonnegative_vectors ?(max_candidates=4096) vectors =
  let n = Array.length vectors in
  if n = 0 then [||] else
  let seen = Hashtbl.create 32 and result = ref [] and attempts = ref 0 in
  let add q =
    if !attempts < max_candidates then begin
      incr attempts;
      let v = primitive (Array.map Q.of_bigint q) in
      if Array.exists (fun x -> Z.sign x < 0) v then ()
      else if Array.for_all (fun x -> Z.equal x Z.zero) v then ()
      else
        let key = Array.to_list v |> List.map Z.to_string |> String.concat "," in
        if not (Hashtbl.mem seen key) then (Hashtbl.add seen key (); result := v :: !result)
    end
  in
  Array.iter add vectors;
  (* The positive cone may not contain a nullspace basis vector. Bounded
     pairwise combinations find useful certificates without trusting them. *)
  for i = 0 to n - 1 do
    if !attempts < max_candidates then
      for j = i + 1 to n - 1 do
        if !attempts < max_candidates then
          for a = -4 to 4 do
            if !attempts < max_candidates then
              for b = -4 to 4 do
                if a <> 0 && b <> 0 && !attempts < max_candidates then
                  let q = Array.mapi (fun k x -> Z.add (Z.mul (Z.of_int a) x) (Z.mul (Z.of_int b) vectors.(j).(k))) vectors.(i) in
                  add q
              done
          done
      done
  done;
  Array.of_list (List.rev !result)

let find inc =
  let basis = basis inc in
  let nonnegative = nonnegative_vectors basis in
  Array.iter (fun v -> if not (verify inc v) then failwith "invalid nonnegative P-invariant") nonnegative;
  { basis; nonnegative; nonnegative_complete=Array.length basis<=1 }
