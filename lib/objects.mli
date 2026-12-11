open Core

type t = Blob of Blob.t | Tree of Tree.t | Commit of Commit.t

val equal : t -> t -> bool
val seralize : t -> string
val deseralize : string -> t Or_error.t
