type t

val init : string -> t

val commit : t -> string -> unit
val switch : t -> string -> unit
val branch : t -> string -> unit