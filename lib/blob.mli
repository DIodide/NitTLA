type t

val create : string -> t
val contents : t -> string
val equal : t -> t -> bool
val seralize : t -> string
val deseralize : string -> t
