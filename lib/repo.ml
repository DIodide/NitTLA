module Nit_hash = Hash
open Core
module Hash = Nit_hash

type t = { root : string; store : Store.t; refs : Refs.t }

let dir_name = ".nit"

(* Builds a handle on an existing .nit under [root]; creates nothing. *)
let open_at (root : string) : t =
  let nit_base_dir = Filename.concat root dir_name in
  {
    root;
    store = Store.create (Filename.concat nit_base_dir "objects");
    refs = Refs.create nit_base_dir;
  }

let root (t : t) : string = t.root

let is_repo (dir : string) : bool =
  Sys_unix.file_exists_exn (Filename.concat (Filename.concat dir dir_name) "HEAD")

let init (root : string) : t =
  let nit_base_dir = Filename.concat root dir_name in
  Core_unix.mkdir_p (Filename.concat nit_base_dir "objects");
  Core_unix.mkdir_p
    (Filename.concat (Filename.concat nit_base_dir "refs") "heads");
  if not (is_repo root) then Refs.set_head (Refs.create nit_base_dir) "main";
  open_at root

(* Like git, look in [start] and then each parent folder for a .nit. *)
let find (start : string) : t =
  let rec search dir =
    if is_repo dir then open_at dir
    else
      let parent = Filename.dirname dir in
      if String.equal parent dir then
        failwith "not a nit repository (run nit init first)"
      else search parent
  in
  search start

let commit (t : t) (msg : string) : unit =
  let branch = Refs.current_branch t.refs in
  let parents = Option.to_list (Refs.get_branch_tip t.refs branch) in
  let tree = Worktree.snapshot ~root:t.root ~ignore_dir:dir_name t.store in
  let commit = Commit.create ~tree ~parents ~message:msg in
  let hash = Or_error.ok_exn (Store.write t.store (Objects.Commit commit)) in
  Refs.set_branch t.refs branch hash

let commit_tree (t : t) (commit_hash : Hash.t) : Hash.t =
  match Or_error.ok_exn (Store.read t.store commit_hash) with
  | Objects.Commit c -> Commit.tree c
  | _ -> failwith "expected commit"

(* Checking out over uncommitted edits would delete them, so switch and merge
   refuse to start until the working directory matches HEAD. *)
let ensure_no_unsaved_changes (t : t) ~(before : string) : unit =
  let committed = Option.map (Refs.get_head_commit t.refs) ~f:(commit_tree t) in
  if Worktree.has_unsaved_changes ~root:t.root ~ignore_dir:dir_name ~committed
  then failwith ("commit or discard changes before " ^ before)

let switch (t : t) (branch : string) : unit =
  match Refs.get_branch_tip t.refs branch with
  | None -> failwith "branch does not exist"
  | Some tip ->
      ensure_no_unsaved_changes t ~before:"switching";
      let tree =
        match Or_error.ok_exn (Store.read t.store tip) with
        | Objects.Commit c -> Commit.tree c
        | _ -> failwith "expected commit"
      in
      Refs.set_head t.refs branch;
      Worktree.checkout ~root:t.root ~ignore_dir:dir_name t.store tree

let branch (t : t) (branch : string) : unit =
  if Refs.branch_exists t.refs branch then ()
  else
    match Refs.get_head_commit t.refs with
    | Some h -> Refs.set_branch t.refs branch h
    | None -> failwith "no commits yet"

let merge (t : t) (other_branch : string) : unit =
  let read_commit (h : Hash.t) : Commit.t =
    match Or_error.ok_exn (Store.read t.store h) with
    | Objects.Commit c -> c
    | _ -> failwith "expected commit"
  in
  let ancestors (h : Hash.t) : String.Set.t =
    let rec walk seen = function
      | [] -> seen
      | cur :: rest ->
          let key = Hash.to_string cur in
          if Set.mem seen key then walk seen rest
          else walk (Set.add seen key) (Commit.parents (read_commit cur) @ rest)
    in
    walk String.Set.empty [ h ]
  in
  let is_ancestor ~ancestor ~descendant =
    Set.mem (ancestors descendant) (Hash.to_string ancestor)
  in
  let merge_base (ours : Hash.t) (theirs : Hash.t) : Hash.t option =
    let their_anc = ancestors theirs in
    let rec bfs seen = function
      | [] -> None
      | cur :: rest ->
          let key = Hash.to_string cur in
          if Set.mem their_anc key then Some cur
          else if Set.mem seen key then bfs seen rest
          else bfs (Set.add seen key) (rest @ Commit.parents (read_commit cur))
    in
    bfs String.Set.empty [ ours ]
  in
  let head_branch = Refs.current_branch t.refs in
  let ours =
    match Refs.get_branch_tip t.refs head_branch with
    | Some h -> h
    | None -> failwith "no commits yet"
  in
  let theirs =
    match Refs.get_branch_tip t.refs other_branch with
    | Some h -> h
    | None -> failwith "branch does not exist"
  in
  let tree_of h = Commit.tree (read_commit h) in
  (* Already up to date touches nothing, so it is allowed with unsaved changes;
     both other cases rewrite the working directory. *)
  if is_ancestor ~ancestor:theirs ~descendant:ours then ()
  else (
    ensure_no_unsaved_changes t ~before:"merging";
    if is_ancestor ~ancestor:ours ~descendant:theirs then (
      let tree = tree_of theirs in
      Refs.set_branch t.refs head_branch theirs;
      Worktree.checkout ~root:t.root ~ignore_dir:dir_name t.store tree)
    else
      let base = Option.map (merge_base ours theirs) ~f:tree_of in
      let tree =
        Worktree.merge_trees t.store ~base
          ~ours:(Some (tree_of ours))
          ~theirs:(Some (tree_of theirs))
      in
      let message =
        sprintf "Merge branch '%s' into %s" other_branch head_branch
      in
      let commit = Commit.create ~tree ~parents:[ ours; theirs ] ~message in
      let hash =
        Or_error.ok_exn (Store.write t.store (Objects.Commit commit))
      in
      Refs.set_branch t.refs head_branch hash;
      Worktree.checkout ~root:t.root ~ignore_dir:dir_name t.store tree)

(* White-box tests that inspect private record fields *)

let with_tmp_dir (f : string -> bool) : bool =
  let dir =
    Core_unix.mkdtemp (Filename.concat Filename.temp_dir_name "nit-repo")
  in
  Exn.protect ~f:(fun () -> f dir) ~finally:(fun () -> Worktree.remove_tree dir)

let%test "init keeps the root it was given" =
  with_tmp_dir (fun dir -> String.equal (init dir).root dir)

let%test "init points refs at <root>/.nit" =
  with_tmp_dir (fun dir ->
      let t = init dir in
      let h = Hash.of_contents "first" in
      Refs.set_branch t.refs "main" h;
      let outside = Refs.create (Filename.concat t.root dir_name) in
      String.equal (Refs.current_branch outside) "main"
      && Option.equal Hash.equal (Refs.get_branch_tip outside "main") (Some h))

let%test "init points the store at <root>/.nit/objects" =
  with_tmp_dir (fun dir ->
      let t = init dir in
      let o = Or_error.ok_exn (Objects.deserialize "blob\000hi") in
      let h = Or_error.ok_exn (Store.write t.store o) in
      Sys_unix.file_exists_exn
        (Filename.concat
           (Filename.concat (Filename.concat t.root dir_name) "objects")
           (Hash.to_string h)))
