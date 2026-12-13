val snapshot : root:string -> ignore_dir:string -> Store.t -> Hash.t
val checkout : root:string -> ignore_dir:string -> Store.t -> Hash.t -> unit

val merge_trees :
  Store.t ->
  base:Hash.t option ->
  ours:Hash.t option ->
  theirs:Hash.t option ->
  Hash.t
