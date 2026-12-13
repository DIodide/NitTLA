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
