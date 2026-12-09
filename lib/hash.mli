type t [@@deriving sexp]

val of_string : string -> t
val to_string : t -> string
val equal : t -> t -> bool
