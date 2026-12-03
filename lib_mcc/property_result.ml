type status =
  | Unknown
  | Proved_true
  | Proved_false
  | Exact_value of Yojson.Safe.t
  | Timeout
  | Unsupported

type t = {
  id : string;
  status : status;
  proof : Yojson.Safe.t option;
  elapsed_seconds : float option;
  method_ : string option;
  model_version : string option;
}

let make ?proof ?elapsed_seconds ?method_ ?model_version id status =
  {id;status;proof;elapsed_seconds;method_;model_version}

let of_verdict (id, value) =
  let status = match value with
    | `Bool true -> Proved_true
    | `Bool false -> Proved_false
    | `Null -> Unknown
    | value -> Exact_value value in
  make id status

let verdict = function
  | Proved_true -> Some (`Bool true)
  | Proved_false -> Some (`Bool false)
  | Exact_value value -> Some value
  | Unknown | Timeout | Unsupported -> None

let to_verdicts results =
  List.filter_map(fun result->Option.map(fun value->result.id,value)(verdict result.status))results

let publish answer = Progress.verdict answer;answer
