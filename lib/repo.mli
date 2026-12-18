type t

val dir_name : string

(** Creates [root/.nit] if needed (keeping an existing HEAD) and opens it. *)
val init : string -> t

(** Opens the repo containing [dir]: [dir] itself or the nearest parent with a
    [.nit]. Fails if there is none; never creates anything. *)
val find : string -> t

(** The folder that contains [.nit]. *)
val root : t -> string

val commit : t -> string -> unit
val switch : t -> string -> unit
val branch : t -> string -> unit
val merge : t -> string -> unit
