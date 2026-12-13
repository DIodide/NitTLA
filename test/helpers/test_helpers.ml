open Core
module Hash = Nit.Hash
module Blob = Nit.Blob
module Tree = Nit.Tree
module Commit = Nit.Commit
module Objects = Nit.Objects
module Store = Nit.Store
module Refs = Nit.Refs
module Worktree = Nit.Worktree
module Repo = Nit.Repo

(* Removes [path] and everything under it. *)
let rec remove_tree (path : string) : unit =
  if Sys_unix.is_directory_exn path then (
    List.iter (Sys_unix.ls_dir path) ~f:(fun name ->
        remove_tree (Filename.concat path name));
    Core_unix.rmdir path)
  else Sys_unix.remove path

(* Each test gets a fresh temp directory, removed afterwards. *)
let with_tmp_dir ?(prefix = "nit-test") (f : string -> bool) : bool =
  let dir = Core_unix.mkdtemp (Filename.concat Filename.temp_dir_name prefix) in
  Exn.protect ~f:(fun () -> f dir) ~finally:(fun () -> remove_tree dir)

let nit_dir root = Filename.concat root Repo.dir_name
let objects_dir root = Filename.concat (nit_dir root) "objects"
let heads_dir root = Filename.concat (Filename.concat (nit_dir root) "refs") "heads"

(* A project on disk plus outside views of its refs and object store, opened
   on the same .nit directory that Repo uses. *)
type env = { root : string; repo : Repo.t; refs : Refs.t; store : Store.t }

(* Repo.init lays out .nit/objects, .nit/refs/heads and HEAD -> main. *)
let make_env (root : string) : env =
  let repo = Repo.init root in
  {
    root;
    repo;
    refs = Refs.create (nit_dir root);
    store = Store.create (objects_dir root);
  }

let with_env (f : env -> bool) : bool =
  with_tmp_dir ~prefix:"nit-repo" (fun dir -> f (make_env dir))

let write_file (env : env) (rel : string) ?(perm = 0o644) (data : string) : unit =
  let path = Filename.concat env.root rel in
  Core_unix.mkdir_p (Filename.dirname path);
  Out_channel.write_all path ~data;
  Core_unix.chmod path ~perm

let read_object (env : env) (h : Hash.t) : Objects.t =
  Or_error.ok_exn (Store.read env.store h)

let read_commit (env : env) (h : Hash.t) : Commit.t =
  match read_object env h with
  | Commit c -> c
  | Blob _ | Tree _ -> failwith "not a commit"

let read_tree (env : env) (h : Hash.t) : Tree.t =
  match read_object env h with
  | Tree tree -> tree
  | Blob _ | Commit _ -> failwith "not a tree"

let read_blob (env : env) (h : Hash.t) : string =
  match read_object env h with
  | Blob b -> Blob.contents b
  | Tree _ | Commit _ -> failwith "not a blob"

let head_commit (env : env) : Commit.t =
  read_commit env (Option.value_exn (Refs.get_head_commit env.refs))

let head_tree (env : env) : Tree.t =
  read_tree env (Commit.tree (head_commit env))

let child_names (tree : Tree.t) : string list =
  List.map (Tree.children tree) ~f:(fun (n : Tree.node) -> n.name)

let find_child (tree : Tree.t) (name : string) : Tree.node =
  List.find_exn (Tree.children tree) ~f:(fun (n : Tree.node) ->
      String.equal n.name name)

let raises (f : unit -> 'a) : bool =
  match f () with _ -> false | exception _ -> true

let sorted (l : string list) : string list = List.sort l ~compare:String.compare
let hash_opt_equal a b = Option.equal Hash.equal a b
let obj_opt_equal a b = Option.equal Objects.equal a b

let h1 = Hash.of_contents "first"
let h2 = Hash.of_contents "second"
