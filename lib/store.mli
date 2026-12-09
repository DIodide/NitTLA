type t

val create : string -> t
val write : t -> Objects.t -> string
val read : t  -> string -> Objects.t
val exists : t -> string -> bool