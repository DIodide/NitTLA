open Core
open Test_helpers

(* init *)

let%test "init creates the objects and refs/heads directories" =
  with_env (fun env ->
      Sys_unix.is_directory_exn (objects_dir env.root)
      && Sys_unix.is_directory_exn (heads_dir env.root))

let%test "init points HEAD at main" =
  with_env (fun env ->
      String.equal (Refs.current_branch env.refs) "main"
      && String.equal
           (In_channel.read_all (Filename.concat (nit_dir env.root) "HEAD"))
           "ref: main")

let%test "init creates no branches" =
  with_env (fun env ->
      List.is_empty (Refs.list_branches env.refs)
      && Option.is_none (Refs.get_head_commit env.refs))

let%test "init creates a root directory that does not exist yet" =
  with_tmp_dir ~prefix:"nit-repo" (fun dir ->
      let root = Filename.concat dir "new-project" in
      let env = make_env root in
      String.equal (Refs.current_branch env.refs) "main")

let%test "a second init keeps HEAD on the branch it was on" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      Refs.set_branch env.refs "feature" h1;
      Refs.set_head env.refs "feature";
      ignore (Repo.init env.root : Repo.t);
      String.equal (Refs.current_branch env.refs) "feature")

let%test "a second init keeps stored objects" =
  with_env (fun env ->
      let o = Or_error.ok_exn (Objects.deserialize "blob\000kept") in
      let h = Or_error.ok_exn (Store.write env.store o) in
      ignore (Repo.init env.root : Repo.t);
      Store.exists env.store h)

let%test "commit works straight after init on a fresh directory" =
  with_env (fun env ->
      Out_channel.write_all (Filename.concat env.root "a.txt") ~data:"hi";
      Repo.commit env.repo "first";
      Option.is_some (Refs.get_branch_tip env.refs "main"))

let%test "a second init on the same root sees the same refs" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      ignore (Repo.init env.root : Repo.t);
      hash_opt_equal (Refs.get_head_commit env.refs) (Some h1))

(* branch *)

let%test "branch points the new branch at the HEAD commit" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      Repo.branch env.repo "feature";
      hash_opt_equal (Refs.get_branch_tip env.refs "feature") (Some h1))

let%test "branch does not move HEAD" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      Repo.branch env.repo "feature";
      String.equal (Refs.current_branch env.refs) "main")

let%test "branch leaves the current branch's tip alone" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      Repo.branch env.repo "feature";
      hash_opt_equal (Refs.get_branch_tip env.refs "main") (Some h1))

let%test "branch on an existing branch does not move it" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      Refs.set_branch env.refs "feature" h2;
      Repo.branch env.repo "feature";
      hash_opt_equal (Refs.get_branch_tip env.refs "feature") (Some h2))

let%test "branch named after the current branch is a no-op" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      Repo.branch env.repo "main";
      hash_opt_equal (Refs.get_branch_tip env.refs "main") (Some h1)
      && List.equal String.equal (Refs.list_branches env.refs) [ "main" ])

let%test "branch uses the tip of whichever branch HEAD is on" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      Refs.set_branch env.refs "dev" h2;
      Refs.set_head env.refs "dev";
      Repo.branch env.repo "feature";
      hash_opt_equal (Refs.get_branch_tip env.refs "feature") (Some h2))

let%test "branch before any commit fails" =
  with_env (fun env -> raises (fun () -> Repo.branch env.repo "feature"))

let%test "branch before any commit creates no branch" =
  with_env (fun env ->
      ignore (raises (fun () -> Repo.branch env.repo "feature") : bool);
      List.is_empty (Refs.list_branches env.refs))

let%test "branch rejects names containing a slash" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      raises (fun () -> Repo.branch env.repo "a/b"))

let%test "branch can create several branches from one commit" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      Repo.branch env.repo "a";
      Repo.branch env.repo "b";
      List.equal String.equal
        (sorted (Refs.list_branches env.refs))
        [ "a"; "b"; "main" ]
      && hash_opt_equal (Refs.get_branch_tip env.refs "a") (Some h1)
      && hash_opt_equal (Refs.get_branch_tip env.refs "b") (Some h1))

(* switch *)

let store_commit (env : env) (message : string) : Hash.t =
  let tree = Or_error.ok_exn (Store.write env.store (Tree (Tree.create []))) in
  let c = Commit.create ~tree ~parents:[] ~message in
  Or_error.ok_exn (Store.write env.store (Commit c))

let%test "switch moves HEAD to an existing branch" =
  with_env (fun env ->
      let c1 = store_commit env "c1" in
      let c2 = store_commit env "c2" in
      Refs.set_branch env.refs "main" c1;
      Refs.set_branch env.refs "dev" c2;
      Repo.switch env.repo "dev";
      String.equal (Refs.current_branch env.refs) "dev")

let%test "switch makes the HEAD commit the new branch's tip" =
  with_env (fun env ->
      let c1 = store_commit env "c1" in
      let c2 = store_commit env "c2" in
      Refs.set_branch env.refs "main" c1;
      Refs.set_branch env.refs "dev" c2;
      Repo.switch env.repo "dev";
      hash_opt_equal (Refs.get_head_commit env.refs) (Some c2))

let%test "switch does not change any branch tips" =
  with_env (fun env ->
      let c1 = store_commit env "c1" in
      let c2 = store_commit env "c2" in
      Refs.set_branch env.refs "main" c1;
      Refs.set_branch env.refs "dev" c2;
      Repo.switch env.repo "dev";
      hash_opt_equal (Refs.get_branch_tip env.refs "main") (Some c1)
      && hash_opt_equal (Refs.get_branch_tip env.refs "dev") (Some c2))

let%test "switch to a missing branch fails" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" (store_commit env "c1");
      raises (fun () -> Repo.switch env.repo "nope"))

let%test "switch to a missing branch leaves HEAD unchanged" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" (store_commit env "c1");
      ignore (raises (fun () -> Repo.switch env.repo "nope") : bool);
      String.equal (Refs.current_branch env.refs) "main")

let%test "switch to a missing branch does not create it" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" (store_commit env "c1");
      ignore (raises (fun () -> Repo.switch env.repo "nope") : bool);
      not (Refs.branch_exists env.refs "nope"))

let%test "switch to the current branch keeps HEAD there" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" (store_commit env "c1");
      Repo.switch env.repo "main";
      String.equal (Refs.current_branch env.refs) "main")

let%test "switch back and forth follows each branch" =
  with_env (fun env ->
      let c1 = store_commit env "c1" in
      let c2 = store_commit env "c2" in
      Refs.set_branch env.refs "main" c1;
      Refs.set_branch env.refs "dev" c2;
      Repo.switch env.repo "dev";
      let on_dev = Refs.get_head_commit env.refs in
      Repo.switch env.repo "main";
      hash_opt_equal on_dev (Some c2)
      && hash_opt_equal (Refs.get_head_commit env.refs) (Some c1))

let%test "switch updates working directory files to match the target branch" =
  with_env (fun env ->
      write_file env "shared.txt" "v1";
      Repo.commit env.repo "base";
      Repo.branch env.repo "feature";
      write_file env "shared.txt" "main-v2";
      write_file env "only-main.txt" "m";
      Repo.commit env.repo "main update";
      Repo.switch env.repo "feature";
      let shared = In_channel.read_all (Filename.concat env.root "shared.txt") in
      let has_only_main =
        Sys_unix.file_exists_exn (Filename.concat env.root "only-main.txt")
      in
      Repo.switch env.repo "main";
      let back_shared =
        In_channel.read_all (Filename.concat env.root "shared.txt")
      in
      let back_only_main =
        Sys_unix.file_exists_exn (Filename.concat env.root "only-main.txt")
      in
      String.equal shared "v1" && (not has_only_main)
      && String.equal back_shared "main-v2"
      && back_only_main)

(* branch and switch together *)

let%test "branch then switch lands on the same commit" =
  with_env (fun env ->
      let c1 = store_commit env "c1" in
      Refs.set_branch env.refs "main" c1;
      Repo.branch env.repo "feature";
      Repo.switch env.repo "feature";
      String.equal (Refs.current_branch env.refs) "feature"
      && hash_opt_equal (Refs.get_head_commit env.refs) (Some c1))

let%test "branch after switch starts from the switched-to branch" =
  with_env (fun env ->
      let c1 = store_commit env "c1" in
      let c2 = store_commit env "c2" in
      Refs.set_branch env.refs "main" c1;
      Refs.set_branch env.refs "dev" c2;
      Repo.switch env.repo "dev";
      Repo.branch env.repo "from-dev";
      hash_opt_equal (Refs.get_branch_tip env.refs "from-dev") (Some c2))

(* commit *)

let%test "first commit moves the current branch to a root commit" =
  with_env (fun env ->
      write_file env "a.txt" "hello\n";
      Repo.commit env.repo "first";
      let c = head_commit env in
      List.is_empty (Commit.parents c)
      && String.equal (Commit.message c) "first"
      && Refs.branch_exists env.refs "main")

let%test "commit keeps HEAD on the same branch" =
  with_env (fun env ->
      write_file env "a.txt" "x";
      Repo.commit env.repo "first";
      String.equal (Refs.current_branch env.refs) "main")

let%test "second commit has the first as its only parent" =
  with_env (fun env ->
      write_file env "a.txt" "one";
      Repo.commit env.repo "first";
      let first = Refs.get_head_commit env.refs in
      write_file env "a.txt" "two";
      Repo.commit env.repo "second";
      List.equal Hash.equal
        (Commit.parents (head_commit env))
        (Option.to_list first))

let%test "commit stores each file as a blob in the tree" =
  with_env (fun env ->
      write_file env "a.txt" "alpha";
      write_file env "b.txt" "beta";
      Repo.commit env.repo "files";
      let tree = head_tree env in
      List.equal String.equal (child_names tree) [ "a.txt"; "b.txt" ]
      && String.equal (read_blob env (find_child tree "a.txt").hash) "alpha"
      && String.equal (read_blob env (find_child tree "b.txt").hash) "beta")

let%test "commit lists tree entries sorted by name" =
  with_env (fun env ->
      List.iter [ "c"; "a"; "b" ] ~f:(fun n -> write_file env n n);
      Repo.commit env.repo "sorted";
      List.equal String.equal (child_names (head_tree env)) [ "a"; "b"; "c" ])

let%test "commit does not snapshot .nit" =
  with_env (fun env ->
      write_file env "a.txt" "x";
      Repo.commit env.repo "no nit";
      not (List.mem (child_names (head_tree env)) Repo.dir_name ~equal:String.equal))

let%test "commit stores subdirectories as nested trees" =
  with_env (fun env ->
      write_file env "src/main.ml" "let () = ()";
      write_file env "top.txt" "top";
      Repo.commit env.repo "nested";
      let src = find_child (head_tree env) "src" in
      let sub = read_tree env src.hash in
      Tree.equal_mode src.mode Tree.Directory
      && List.equal String.equal (child_names sub) [ "main.ml" ]
      && String.equal
           (read_blob env (find_child sub "main.ml").hash)
           "let () = ()")

let%test "commit records executable files as Executable" =
  with_env (fun env ->
      write_file env "run.sh" ~perm:0o755 "#!/bin/sh";
      write_file env "plain.txt" "x";
      Repo.commit env.repo "modes";
      let tree = head_tree env in
      Tree.equal_mode (find_child tree "run.sh").mode Tree.Executable
      && Tree.equal_mode (find_child tree "plain.txt").mode Tree.File)

let%test "commit of an empty working directory uses the empty tree" =
  with_env (fun env ->
      Repo.commit env.repo "empty";
      List.is_empty (Tree.children (head_tree env)))

let%test "unchanged contents give the same tree hash" =
  with_env (fun env ->
      write_file env "a.txt" "same";
      Repo.commit env.repo "one";
      let tree1 = Commit.tree (head_commit env) in
      Repo.commit env.repo "two";
      Hash.equal tree1 (Commit.tree (head_commit env)))

let%test "changing a file changes the tree hash" =
  with_env (fun env ->
      write_file env "a.txt" "before";
      Repo.commit env.repo "one";
      let tree1 = Commit.tree (head_commit env) in
      write_file env "a.txt" "after";
      Repo.commit env.repo "two";
      not (Hash.equal tree1 (Commit.tree (head_commit env))))

let%test "commit only moves the current branch" =
  with_env (fun env ->
      write_file env "a.txt" "x";
      Repo.commit env.repo "base";
      Repo.branch env.repo "feature";
      let base = Refs.get_head_commit env.refs in
      Repo.switch env.repo "feature";
      write_file env "a.txt" "y";
      Repo.commit env.repo "on feature";
      hash_opt_equal (Refs.get_branch_tip env.refs "main") base
      && not (hash_opt_equal (Refs.get_branch_tip env.refs "feature") base))

let%test "commit on a switched-to branch has that branch's tip as parent" =
  with_env (fun env ->
      write_file env "a.txt" "x";
      Repo.commit env.repo "base";
      let base = Option.value_exn (Refs.get_head_commit env.refs) in
      Repo.branch env.repo "feature";
      Repo.switch env.repo "feature";
      Repo.commit env.repo "on feature";
      List.equal Hash.equal (Commit.parents (head_commit env)) [ base ])

(* switch refuses to run over unsaved changes *)

let read_disk (env : env) (rel : string) : string =
  In_channel.read_all (Filename.concat env.root rel)

(* main and feature both start at a commit with a.txt = "v1"; feature then
   commits a.txt = "feature". Leaves HEAD on main. *)
let two_branches (env : env) : unit =
  write_file env "a.txt" "v1";
  Repo.commit env.repo "base";
  Repo.branch env.repo "feature";
  Repo.switch env.repo "feature";
  write_file env "a.txt" "feature";
  Repo.commit env.repo "feature edit";
  Repo.switch env.repo "main"

let%test "switch with an edited file fails and keeps the edit" =
  with_env (fun env ->
      two_branches env;
      write_file env "a.txt" "unsaved";
      raises (fun () -> Repo.switch env.repo "feature")
      && String.equal (read_disk env "a.txt") "unsaved"
      && String.equal (Refs.current_branch env.refs) "main")

let%test "switch with a new file fails and keeps the file" =
  with_env (fun env ->
      two_branches env;
      write_file env "notes.txt" "draft";
      raises (fun () -> Repo.switch env.repo "feature")
      && String.equal (read_disk env "notes.txt") "draft")

let%test "switch with a deleted file fails" =
  with_env (fun env ->
      two_branches env;
      Sys_unix.remove (Filename.concat env.root "a.txt");
      raises (fun () -> Repo.switch env.repo "feature")
      && String.equal (Refs.current_branch env.refs) "main")

let%test "switch to a missing branch is reported before unsaved changes" =
  with_env (fun env ->
      two_branches env;
      write_file env "a.txt" "unsaved";
      match Repo.switch env.repo "nope" with
      | () -> false
      | exception Failure msg -> String.equal msg "branch does not exist")

let%test "switch works again once the changes are committed" =
  with_env (fun env ->
      two_branches env;
      write_file env "a.txt" "main v2";
      Repo.commit env.repo "main edit";
      Repo.switch env.repo "feature";
      String.equal (read_disk env "a.txt") "feature")

(* find: every command except init opens an existing repo *)

let%test "find opens a repo made by init" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      let found = Repo.find env.root in
      Repo.branch found "feature";
      hash_opt_equal (Refs.get_branch_tip env.refs "feature") (Some h1))

let%test "find from a subfolder uses the parent's repo and creates nothing" =
  with_env (fun env ->
      Refs.set_branch env.refs "main" h1;
      let sub = Filename.concat env.root "src/deep" in
      Core_unix.mkdir_p sub;
      Repo.branch (Repo.find sub) "feature";
      hash_opt_equal (Refs.get_branch_tip env.refs "feature") (Some h1)
      && not (Sys_unix.file_exists_exn (Filename.concat sub Repo.dir_name)))

let%test "find fails outside a repo and creates no .nit" =
  with_tmp_dir ~prefix:"nit-norepo" (fun dir ->
      let failed =
        match Repo.find dir with
        | (_ : Repo.t) -> false
        | exception Failure msg -> String.is_prefix msg ~prefix:"not a nit repository"
      in
      failed && not (Sys_unix.file_exists_exn (nit_dir dir)))
