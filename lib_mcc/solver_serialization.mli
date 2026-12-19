(** Shared PNML and property XML writers for component and temporal workers. *)

(** Escape XML text and attribute metacharacters. *)
val xml_escape : string -> string

(** Write a temporary P/T component as escaped PNML, retaining exact arc weights and initial
    markings. *)
val write_component_pnml : string -> Petri.t -> unit

(** Write an XML element around the supplied body callback. *)
val xml_element : out_channel -> string -> (unit -> unit) -> unit

(** Write escaped text in a named XML element. *)
val xml_value : out_channel -> string -> string -> unit

(** Record request integer through the configured output or callback. *)
val write_request_integer : out_channel -> Property.integer -> unit

(** Record request formula through the configured output or callback. *)
val write_request_formula : out_channel -> Property.formula -> unit

(** Serialize property ASTs as escaped MCC property XML. *)
val write_request_properties : string -> Property.t list -> unit

(** Write a temporary property file, pass its path to the callback and remove it even when the
    callback raises. *)
val with_request_properties : Property.t list -> (string -> 'a) -> 'a
