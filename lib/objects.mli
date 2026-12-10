open Core

type t

val equal : t -> t -> bool
val seralize : t -> string
val deseralize : string -> t Or_error.t
