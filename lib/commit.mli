type t

val create : tree:Hash.t -> parents:Hash.t list -> message:string -> t
val tree : t -> Hash.t
val parents : t -> Hash.t list
val message : t -> string
val equal : t -> t -> bool
val seralize : t -> string
val deseralize : string -> t
