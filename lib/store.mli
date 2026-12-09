type t

val create : string -> t
val write : t -> Objects.t -> Hash.t
val read : t -> Hash.t -> Objects.t
val exists : t -> Hash.t -> bool