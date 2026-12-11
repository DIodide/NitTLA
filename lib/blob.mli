type t

val create : string -> t
val contents : t -> string
val equal : t -> t -> bool
val serialize : t -> string
val deserialize : string -> t
