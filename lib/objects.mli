open Core

type t = Blob of Blob.t | Tree of Tree.t | Commit of Commit.t

val equal : t -> t -> bool
val serialize : t -> string
val deserialize : string -> t Or_error.t
