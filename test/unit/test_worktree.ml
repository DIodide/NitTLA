open Core
open Test_helpers

let%test "snapshot and checkout round-trip nested files and executable permissions" =
  with_env (fun env ->
      write_file env "a.txt" "alpha";
      write_file env "sub/b.txt" "beta";
      write_file env "run.sh" ~perm:0o755 "#!/bin/sh";
      let h1 =
        Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store
      in
      write_file env "a.txt" "changed";
      write_file env "extra.txt" "junk";
      Worktree.checkout ~root:env.root ~ignore_dir:Repo.dir_name env.store h1;
      let h2 =
        Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store
      in
      Hash.equal h1 h2
      && (not (Sys_unix.file_exists_exn (Filename.concat env.root "extra.txt")))
      && Sys_unix.is_directory_exn (nit_dir env.root)
      && (Core_unix.stat (Filename.concat env.root "run.sh")).st_perm land 0o111
         <> 0)

let%test "merge_trees combines disjoint changes and rejects conflicts" =
  with_env (fun env ->
      write_file env "shared.txt" "base";
      let base =
        Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store
      in
      write_file env "ours.txt" "o";
      let ours =
        Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store
      in
      Worktree.checkout ~root:env.root ~ignore_dir:Repo.dir_name env.store base;
      write_file env "theirs.txt" "t";
      let theirs =
        Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store
      in
      let merged =
        Worktree.merge_trees env.store ~base:(Some base) ~ours:(Some ours)
          ~theirs:(Some theirs)
      in
      let names = child_names (read_tree env merged) in
      write_file env "shared.txt" "conflict-t";
      let bad_theirs =
        Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store
      in
      Worktree.checkout ~root:env.root ~ignore_dir:Repo.dir_name env.store base;
      write_file env "shared.txt" "conflict-o";
      let bad_ours =
        Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store
      in
      List.equal String.equal names [ "ours.txt"; "shared.txt"; "theirs.txt" ]
      && raises (fun () ->
             Worktree.merge_trees env.store ~base:(Some base)
               ~ours:(Some bad_ours) ~theirs:(Some bad_theirs)))

(* has_unsaved_changes *)

let unsaved (env : env) ~(committed : Hash.t option) : bool =
  Worktree.has_unsaved_changes ~root:env.root ~ignore_dir:Repo.dir_name
    ~committed

let snap (env : env) : Hash.t =
  Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store

let%test "no commit and an empty directory has no unsaved changes" =
  with_env (fun env -> not (unsaved env ~committed:None))

let%test "no commit and any file counts as unsaved" =
  with_env (fun env ->
      write_file env "a.txt" "a";
      unsaved env ~committed:None)

let%test "a directory matching the committed tree has no unsaved changes" =
  with_env (fun env ->
      write_file env "a.txt" "a";
      write_file env "sub/b.txt" "b";
      let committed = Some (snap env) in
      not (unsaved env ~committed))

let%test "edited, added, deleted and chmod-ed files all count as unsaved" =
  with_env (fun env ->
      write_file env "a.txt" "a";
      write_file env "b.txt" "b";
      let committed = Some (snap env) in
      let changed (f : unit -> unit) (undo : unit -> unit) : bool =
        f ();
        let result = unsaved env ~committed in
        undo ();
        result
      in
      let path rel = Filename.concat env.root rel in
      changed (fun () -> write_file env "a.txt" "edited")
        (fun () -> write_file env "a.txt" "a")
      && changed (fun () -> write_file env "new.txt" "n")
           (fun () -> Sys_unix.remove (path "new.txt"))
      && changed (fun () -> Sys_unix.remove (path "b.txt"))
           (fun () -> write_file env "b.txt" "b")
      && changed (fun () -> Core_unix.chmod (path "a.txt") ~perm:0o755)
           (fun () -> Core_unix.chmod (path "a.txt") ~perm:0o644)
      && not (unsaved env ~committed))

let%test "has_unsaved_changes writes nothing to the store" =
  with_env (fun env ->
      write_file env "a.txt" "never committed";
      ignore (unsaved env ~committed:None : bool);
      List.is_empty (Sys_unix.ls_dir (objects_dir env.root)))

(* .git is never tracked, compared or deleted *)

let%test ".git is left out of snapshots and survives checkout" =
  with_env (fun env ->
      write_file env "a.txt" "alpha";
      let without_git =
        Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store
      in
      write_file env ".git/HEAD" "ref: refs/heads/main";
      let with_git =
        Worktree.snapshot ~root:env.root ~ignore_dir:Repo.dir_name env.store
      in
      Worktree.checkout ~root:env.root ~ignore_dir:Repo.dir_name env.store
        with_git;
      Hash.equal without_git with_git
      && String.equal
           (In_channel.read_all (Filename.concat env.root ".git/HEAD"))
           "ref: refs/heads/main")

let%test "changes inside .git are not unsaved changes" =
  with_env (fun env ->
      write_file env "a.txt" "alpha";
      let committed = snap env in
      write_file env ".git/index" "anything";
      not (unsaved env ~committed:(Some committed)))
