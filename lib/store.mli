type t

val write : t -> Objects.t -> Hash.t
val read : t -> Hash.t -> Objects.t Core.Or_error.t
val exists : t -> Hash.t -> bool
