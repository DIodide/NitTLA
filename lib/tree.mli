type mode = File | Executable | Directory [@@deriving equal]
type node = { mode : mode; name : string; hash : Hash.t }
type t

val create : node list -> t
val children : t -> node list
val equal : t -> t -> bool
val serialize : t -> string
val deserialize : string -> t
