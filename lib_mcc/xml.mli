(** Restricted XML loading and tree access. Malformed input raises [Status.Error]. *)

type t =
    E of string * string * ((string * string) * string) list * t list
  | D of string

(** Return an XML element name, or [#text] for a text node. *)
val tag : t -> string

(** Return an XML element's children, or an empty list for text. *)
val children : t -> t list

(** Return only element children of an XML node. *)
val elements : t -> t list

(** Select element children having the requested tag. *)
val named : string -> t -> t list

(** Read a required unqualified XML attribute; missing attributes raise [Status.Error]. *)
val attr : string -> t -> string

(** Concatenate and trim the text content of an XML subtree. *)
val text : t -> string

(** Require exactly one XML child with the requested tag. *)
val one : string -> t -> t

(** Read zero or one matching XML child; duplicates raise [Status.Error]. *)
val optional : string -> t -> t option

(** Read and parse the supplied input file; I/O and validation failures propagate. *)
val load :
  ?on_start:(string list -> string -> Xmlm.attribute list -> unit) ->
  ?keep_child:(string list -> t -> bool) -> string -> t
