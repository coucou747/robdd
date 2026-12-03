type t = Solved | Unsupported | Variable_limit | Timeout | Out_of_memory | Bound_exceeded | Invalid_input | Internal_error
let to_string = function Solved->"SOLVED" | Unsupported | Variable_limit->"UNSUPPORTED" | Timeout->"TIMEOUT" | Out_of_memory->"OUT_OF_MEMORY" | Bound_exceeded->"BOUND_EXCEEDED" | Invalid_input->"INVALID_INPUT" | Internal_error->"INTERNAL_ERROR"
exception Error of t * string
let fail status message = raise (Error(status,message))
