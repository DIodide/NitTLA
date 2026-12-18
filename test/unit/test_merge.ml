open Core
open Test_helpers

let read_disk (env : env) (rel : string) : string =
  In_channel.read_all (Filename.concat env.root rel)

let disk_exists (env : env) (rel : string) : bool =
  Sys_unix.file_exists_exn (Filename.concat env.root rel)

let remove_disk (env : env) (rel : string) : unit =
  Sys_unix.remove (Filename.concat env.root rel)

(* error guards *)

let%test "merge fails when current branch has no commits" =
  with_env (fun env -> raises (fun () -> Repo.merge env.repo "main"))

let%test "merge fails when target branch does not exist" =
  with_env (fun env ->
      write_file env "a.txt" "v1";
      Repo.commit env.repo "init";
      raises (fun () -> Repo.merge env.repo "nope"))

(* already up to date *)

let%test "merge with self is a no-op" =
  with_env (fun env ->
      write_file env "a.txt" "v1";
      Repo.commit env.repo "init";
      let before = Refs.get_head_commit env.refs in
      Repo.merge env.repo "main";
      hash_opt_equal (Refs.get_head_commit env.refs) before)

let%test "merge when target is already an ancestor is a no-op" =
  with_env (fun env ->
      write_file env "a.txt" "v1";
      Repo.commit env.repo "c1";
      Repo.branch env.repo "topic";
      write_file env "a.txt" "v2";
      Repo.commit env.repo "c2";
      let before = Refs.get_head_commit env.refs in
      Repo.merge env.repo "topic";
      hash_opt_equal (Refs.get_head_commit env.refs) before
      && String.equal (read_disk env "a.txt") "v2")

(* fast-forward *)

let%test "fast-forward advances HEAD ref without creating a new commit and updates disk" =
  with_env (fun env ->
      write_file env "a.txt" "v1";
      Repo.commit env.repo "c1";
      Repo.branch env.repo "topic";
      write_file env "a.txt" "v2";
      write_file env "b.txt" "added";
      Repo.commit env.repo "c2";
      let c2 = Option.value_exn (Refs.get_branch_tip env.refs "main") in
      Repo.switch env.repo "topic";
      Repo.merge env.repo "main";
      hash_opt_equal (Refs.get_branch_tip env.refs "topic") (Some c2)
      && String.equal (Refs.current_branch env.refs) "topic"
      && String.equal (read_disk env "a.txt") "v2"
      && String.equal (read_disk env "b.txt") "added")

(* 3-way merge *)

let%test "3-way merge creates 2-parent commit and updates working directory" =
  with_env (fun env ->
      write_file env "base.txt" "base";
      Repo.commit env.repo "base";
      Repo.branch env.repo "topic";
      write_file env "main.txt" "from main";
      Repo.commit env.repo "main work";
      let main_tip = Option.value_exn (Refs.get_branch_tip env.refs "main") in
      Repo.switch env.repo "topic";
      write_file env "topic.txt" "from topic";
      Repo.commit env.repo "topic work";
      let topic_tip = Option.value_exn (Refs.get_branch_tip env.refs "topic") in
      Repo.merge env.repo "main";
      let merged = head_commit env in
      List.equal Hash.equal (Commit.parents merged) [ topic_tip; main_tip ]
      && hash_opt_equal (Refs.get_branch_tip env.refs "main") (Some main_tip)
      && String.equal (read_disk env "base.txt") "base"
      && String.equal (read_disk env "main.txt") "from main"
      && String.equal (read_disk env "topic.txt") "from topic")

let%test "3-way merge combines nested directories, deletions, and executable mode" =
  with_env (fun env ->
      write_file env "src/keep.ml" "keep";
      write_file env "old.txt" "drop me";
      Repo.commit env.repo "base";
      Repo.branch env.repo "topic";
      remove_disk env "old.txt";
      write_file env "src/a.ml" "let a = 1";
      Repo.commit env.repo "main changes";
      Repo.switch env.repo "topic";
      write_file env "src/b.ml" "let b = 2";
      write_file env "run.sh" ~perm:0o755 "#!/bin/sh";
      Repo.commit env.repo "topic changes";
      Repo.merge env.repo "main";
      (not (disk_exists env "old.txt"))
      && String.equal (read_disk env "src/keep.ml") "keep"
      && String.equal (read_disk env "src/a.ml") "let a = 1"
      && String.equal (read_disk env "src/b.ml") "let b = 2"
      && (Core_unix.stat (Filename.concat env.root "run.sh")).st_perm land 0o111
         <> 0)

let%test "3-way merge accepts identical edits on both branches without conflict" =
  with_env (fun env ->
      write_file env "a.txt" "v1";
      Repo.commit env.repo "base";
      Repo.branch env.repo "topic";
      write_file env "a.txt" "same";
      Repo.commit env.repo "main edit";
      Repo.switch env.repo "topic";
      write_file env "a.txt" "same";
      write_file env "extra.txt" "topic only";
      Repo.commit env.repo "topic edit";
      Repo.merge env.repo "main";
      List.length (Commit.parents (head_commit env)) = 2
      && String.equal (read_disk env "a.txt") "same"
      && String.equal (read_disk env "extra.txt") "topic only")

(* conflicts *)

let%test "3-way merge raises on conflict and leaves refs and working dir untouched" =
  with_env (fun env ->
      write_file env "a.txt" "base";
      Repo.commit env.repo "base";
      Repo.branch env.repo "topic";
      write_file env "a.txt" "main version";
      Repo.commit env.repo "main edit";
      let main_tip = Refs.get_branch_tip env.refs "main" in
      Repo.switch env.repo "topic";
      write_file env "a.txt" "topic version";
      Repo.commit env.repo "topic edit";
      let topic_tip = Refs.get_branch_tip env.refs "topic" in
      raises (fun () -> Repo.merge env.repo "main")
      && hash_opt_equal (Refs.get_branch_tip env.refs "topic") topic_tip
      && hash_opt_equal (Refs.get_branch_tip env.refs "main") main_tip
      && String.equal (read_disk env "a.txt") "topic version")

(* merge refuses to run over unsaved changes *)

let%test "merge with an edited file fails and leaves refs and the edit alone" =
  with_env (fun env ->
      write_file env "a.txt" "v1";
      Repo.commit env.repo "base";
      Repo.branch env.repo "topic";
      Repo.switch env.repo "topic";
      write_file env "b.txt" "topic";
      Repo.commit env.repo "topic work";
      Repo.switch env.repo "main";
      let main_tip = Refs.get_branch_tip env.refs "main" in
      write_file env "a.txt" "unsaved";
      raises (fun () -> Repo.merge env.repo "topic")
      && hash_opt_equal (Refs.get_branch_tip env.refs "main") main_tip
      && String.equal (read_disk env "a.txt") "unsaved"
      && not (disk_exists env "b.txt"))

let%test "merge that is already up to date is allowed with unsaved changes" =
  with_env (fun env ->
      write_file env "a.txt" "v1";
      Repo.commit env.repo "base";
      Repo.branch env.repo "topic";
      write_file env "a.txt" "unsaved";
      Repo.merge env.repo "topic";
      String.equal (read_disk env "a.txt") "unsaved")
