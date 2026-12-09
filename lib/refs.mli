type t
type hash 

val create : string -> t

val current_branch : t -> string
val set_head : t -> string -> unit

val get_branch_tip : t -> string -> hash option
val get_head_commit : t -> hash option
val set_branch : t -> string -> hash -> unit
val branch_exists : t -> string -> bool
val list_branches : t -> string list 
