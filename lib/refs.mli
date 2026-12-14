type t

val create : string -> t
val current_branch : t -> string
val set_head : t -> string -> unit
val get_branch_tip : t -> string -> Hash.t option
val get_head_commit : t -> Hash.t option
val set_branch : t -> string -> Hash.t -> unit
val branch_exists : t -> string -> bool
val list_branches : t -> string list
val valid_branch_name : string -> bool
