type violation = { place:int; previous:Z.t; required:Z.t; certified:bool }
type witness = { transition:string; variables:int option; violations:violation list }
exception Overflow of witness
