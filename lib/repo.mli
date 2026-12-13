type t

val dir_name : string

val init : string -> t
val commit : t -> string -> unit
val switch : t -> string -> unit
val branch : t -> string -> unit
val merge : t -> string -> unit
