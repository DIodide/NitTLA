(** Every function here skips [ignore_dir] and [.git]: they are never
    snapshotted, compared or deleted. *)

(** Writes the working directory under [root] (skipping [ignore_dir]) into
    [store] and returns the hash of its tree. *)
val snapshot : root:string -> ignore_dir:string -> Store.t -> Hash.t

(** Whether the working directory differs from the tree [committed], without
    writing anything. [None] means there is no commit yet, which counts as the
    empty tree. *)
val has_unsaved_changes :
  root:string -> ignore_dir:string -> committed:Hash.t option -> bool

(** Deletes [path] and everything under it. *)
val remove_tree : string -> unit

val checkout : root:string -> ignore_dir:string -> Store.t -> Hash.t -> unit

val merge_trees :
  Store.t ->
  base:Hash.t option ->
  ours:Hash.t option ->
  theirs:Hash.t option ->
  Hash.t
