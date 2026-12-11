module Nit_hash = Hash
open Core
module Hash = Nit_hash

type t = { root : string; store : Store.t; refs : Refs.t }

let dir_name = ".nit"

let init (root : string) : t =
  let nit_base_dir = Filename.concat root dir_name in
  let objects_dir = Filename.concat nit_base_dir "objects" in
  Core_unix.mkdir_p objects_dir;
  Core_unix.mkdir_p (Filename.concat (Filename.concat nit_base_dir "refs") "heads");
  let refs = Refs.create nit_base_dir in
  if not (Sys_unix.file_exists_exn (Filename.concat nit_base_dir "HEAD")) then
    Refs.set_head refs "main";
  { root; store = Store.create objects_dir; refs }

let commit (t : t) (msg : string) : unit =
  let branch = Refs.current_branch t.refs in
  let parents = Option.to_list (Refs.get_branch_tip t.refs branch) in
  let rec write_tree (dir : string) : Hash.t =
    let children =
      Sys_unix.ls_dir dir
      |> List.filter ~f:(fun name -> not (String.equal name dir_name))
      |> List.sort ~compare:String.compare
      |> List.map ~f:(fun name ->
        let path = Filename.concat dir name in
        let mode, hash =
          if Sys_unix.is_directory_exn path then
            (Tree.Directory, write_tree path)
          else
            let mode =
              if (Core_unix.stat path).st_perm land 0o111 <> 0 then
                Tree.Executable
              else Tree.File
            in
            let contents = In_channel.read_all path in
            (mode, Or_error.ok_exn (Store.write t.store (Objects.Blob (Blob.create contents))))
        in
        ({ mode; name; hash } : Tree.node))
    in
    Or_error.ok_exn (Store.write t.store (Objects.Tree (Tree.create children)))
  in
  let tree = write_tree t.root in
  let commit = Commit.create ~tree ~parents ~message:msg in
  let hash = Or_error.ok_exn (Store.write t.store (Objects.Commit commit)) in
  Refs.set_branch t.refs branch hash

let switch (t : t) (branch : string) : unit =
  let branch_exists = Refs.branch_exists t.refs branch in
  if branch_exists then (
    Refs.set_head t.refs branch
  ) else (
    failwith "branch does not exist"
  )

let branch (t : t) (branch: string) : unit =
  let branch_exists = Refs.branch_exists t.refs branch in
  if branch_exists then (
    ()
  ) else (
    match Refs.get_head_commit t.refs with
    | Some h -> Refs.set_branch t.refs branch h
    | None -> failwith "no commits yet"
  )

  (* Testing *)

(* Removes [path] and everything under it. *)
let rec remove_tree (path : string) : unit =
  if Sys_unix.is_directory_exn path then (
    List.iter (Sys_unix.ls_dir path) ~f:(fun name ->
        remove_tree (Filename.concat path name));
    Core_unix.rmdir path)
  else Sys_unix.remove path

let nit_dir (t : t) : string = Filename.concat t.root dir_name

(* Each test gets a fresh temp directory, removed afterwards. *)
let with_tmp_dir (f : string -> bool) : bool =
  let dir = Core_unix.mkdtemp (Filename.concat Filename.temp_dir_name "nit-repo") in
  Exn.protect ~f:(fun () -> f dir) ~finally:(fun () -> remove_tree dir)

(* A repo freshly initialised in its own temp directory. *)
let with_repo (f : t -> bool) : bool = with_tmp_dir (fun dir -> f (init dir))

let h1 = Hash.of_contents "first"
let h2 = Hash.of_contents "second"

let hash_opt_equal (a : Hash.t option) (b : Hash.t option) : bool =
  Option.equal Hash.equal a b

let raises (f : unit -> unit) : bool =
  match f () with () -> false | exception _ -> true

let sorted (l : string list) : string list = List.sort l ~compare:String.compare

(* init *)

let%test "init keeps the root it was given" =
  with_tmp_dir (fun dir -> String.equal (init dir).root dir)

let%test "init creates the objects and refs/heads directories" =
  with_repo (fun t ->
      Sys_unix.is_directory_exn (Filename.concat (nit_dir t) "objects")
      && Sys_unix.is_directory_exn
           (Filename.concat (Filename.concat (nit_dir t) "refs") "heads"))

let%test "init points HEAD at main" =
  with_repo (fun t ->
      String.equal (Refs.current_branch t.refs) "main"
      && String.equal
           (In_channel.read_all (Filename.concat (nit_dir t) "HEAD"))
           "ref: main")

let%test "init creates no branches" =
  with_repo (fun t ->
      List.is_empty (Refs.list_branches t.refs)
      && Option.is_none (Refs.get_head_commit t.refs))

let%test "init creates a root directory that does not exist yet" =
  with_tmp_dir (fun dir ->
      let root = Filename.concat dir "new-project" in
      let t = init root in
      String.equal (Refs.current_branch t.refs) "main")

let%test "a second init keeps HEAD on the branch it was on" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      Refs.set_branch t.refs "feature" h1;
      Refs.set_head t.refs "feature";
      let t' = init t.root in
      String.equal (Refs.current_branch t'.refs) "feature")

let%test "a second init keeps stored objects" =
  with_repo (fun t ->
      let o = Or_error.ok_exn (Objects.deserialize "blob\000kept") in
      let h = Or_error.ok_exn (Store.write t.store o) in
      let t' = init t.root in
      Store.exists t'.store h)

let%test "commit works straight after init on a fresh directory" =
  with_repo (fun t ->
      Out_channel.write_all (Filename.concat t.root "a.txt") ~data:"hi";
      commit t "first";
      Option.is_some (Refs.get_branch_tip t.refs "main"))

let%test "init points refs at <root>/.nit" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      let outside = Refs.create (nit_dir t) in
      String.equal (Refs.current_branch outside) "main"
      && hash_opt_equal (Refs.get_branch_tip outside "main") (Some h1))

let%test "init points the store at <root>/.nit/objects" =
  with_repo (fun t ->
      let o = Or_error.ok_exn (Objects.deserialize "blob\000hi") in
      let h = Or_error.ok_exn (Store.write t.store o) in
      Sys_unix.file_exists_exn
        (Filename.concat
           (Filename.concat (nit_dir t) "objects")
           (Hash.to_string h)))

let%test "a second init on the same root sees the same refs" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      let t' = init t.root in
      hash_opt_equal (Refs.get_head_commit t'.refs) (Some h1))

(* branch *)

let%test "branch points the new branch at the HEAD commit" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      branch t "feature";
      hash_opt_equal (Refs.get_branch_tip t.refs "feature") (Some h1))

let%test "branch does not move HEAD" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      branch t "feature";
      String.equal (Refs.current_branch t.refs) "main")

let%test "branch leaves the current branch's tip alone" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      branch t "feature";
      hash_opt_equal (Refs.get_branch_tip t.refs "main") (Some h1))

let%test "branch on an existing branch does not move it" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      Refs.set_branch t.refs "feature" h2;
      branch t "feature";
      hash_opt_equal (Refs.get_branch_tip t.refs "feature") (Some h2))

let%test "branch named after the current branch is a no-op" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      branch t "main";
      hash_opt_equal (Refs.get_branch_tip t.refs "main") (Some h1)
      && List.equal String.equal (Refs.list_branches t.refs) [ "main" ])

let%test "branch uses the tip of whichever branch HEAD is on" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      Refs.set_branch t.refs "dev" h2;
      Refs.set_head t.refs "dev";
      branch t "feature";
      hash_opt_equal (Refs.get_branch_tip t.refs "feature") (Some h2))

let%test "branch before any commit fails" =
  with_repo (fun t -> raises (fun () -> branch t "feature"))

let%test "branch before any commit creates no branch" =
  with_repo (fun t ->
      ignore (raises (fun () -> branch t "feature") : bool);
      List.is_empty (Refs.list_branches t.refs))

let%test "branch rejects names containing a slash" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      raises (fun () -> branch t "a/b"))

let%test "branch can create several branches from one commit" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      branch t "a";
      branch t "b";
      List.equal String.equal
        (sorted (Refs.list_branches t.refs))
        [ "a"; "b"; "main" ]
      && hash_opt_equal (Refs.get_branch_tip t.refs "a") (Some h1)
      && hash_opt_equal (Refs.get_branch_tip t.refs "b") (Some h1))

(* switch *)

let%test "switch moves HEAD to an existing branch" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      Refs.set_branch t.refs "dev" h2;
      switch t "dev";
      String.equal (Refs.current_branch t.refs) "dev")

let%test "switch makes the HEAD commit the new branch's tip" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      Refs.set_branch t.refs "dev" h2;
      switch t "dev";
      hash_opt_equal (Refs.get_head_commit t.refs) (Some h2))

let%test "switch does not change any branch tips" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      Refs.set_branch t.refs "dev" h2;
      switch t "dev";
      hash_opt_equal (Refs.get_branch_tip t.refs "main") (Some h1)
      && hash_opt_equal (Refs.get_branch_tip t.refs "dev") (Some h2))

let%test "switch to a missing branch fails" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      raises (fun () -> switch t "nope"))

let%test "switch to a missing branch leaves HEAD unchanged" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      ignore (raises (fun () -> switch t "nope") : bool);
      String.equal (Refs.current_branch t.refs) "main")

let%test "switch to a missing branch does not create it" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      ignore (raises (fun () -> switch t "nope") : bool);
      not (Refs.branch_exists t.refs "nope"))

let%test "switch to the current branch keeps HEAD there" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      switch t "main";
      String.equal (Refs.current_branch t.refs) "main")

let%test "switch back and forth follows each branch" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      Refs.set_branch t.refs "dev" h2;
      switch t "dev";
      let on_dev = Refs.get_head_commit t.refs in
      switch t "main";
      hash_opt_equal on_dev (Some h2)
      && hash_opt_equal (Refs.get_head_commit t.refs) (Some h1))

(* branch and switch together *)

let%test "branch then switch lands on the same commit" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      branch t "feature";
      switch t "feature";
      String.equal (Refs.current_branch t.refs) "feature"
      && hash_opt_equal (Refs.get_head_commit t.refs) (Some h1))

let%test "branch after switch starts from the switched-to branch" =
  with_repo (fun t ->
      Refs.set_branch t.refs "main" h1;
      Refs.set_branch t.refs "dev" h2;
      switch t "dev";
      branch t "from-dev";
      hash_opt_equal (Refs.get_branch_tip t.refs "from-dev") (Some h2))

(* commit *)

let write_file (t : t) (rel : string) ?(perm = 0o644) (data : string) : unit =
  let path = Filename.concat t.root rel in
  Core_unix.mkdir_p (Filename.dirname path);
  Out_channel.write_all path ~data;
  Core_unix.chmod path ~perm

let read_object (t : t) (h : Hash.t) : Objects.t =
  Or_error.ok_exn (Store.read t.store h)

let head_commit (t : t) : Commit.t =
  match read_object t (Option.value_exn (Refs.get_head_commit t.refs)) with
  | Commit c -> c
  | Blob _ | Tree _ -> failwith "HEAD is not a commit"

let read_tree (t : t) (h : Hash.t) : Tree.t =
  match read_object t h with
  | Tree tree -> tree
  | Blob _ | Commit _ -> failwith "not a tree"

let read_blob (t : t) (h : Hash.t) : string =
  match read_object t h with
  | Blob b -> Blob.contents b
  | Tree _ | Commit _ -> failwith "not a blob"

let child_names (tree : Tree.t) : string list =
  List.map (Tree.children tree) ~f:(fun (n : Tree.node) -> n.name)

let find_child (tree : Tree.t) (name : string) : Tree.node =
  List.find_exn (Tree.children tree) ~f:(fun (n : Tree.node) ->
      String.equal n.name name)

let head_tree (t : t) : Tree.t = read_tree t (Commit.tree (head_commit t))

let%test "first commit moves the current branch to a root commit" =
  with_repo (fun t ->
      write_file t "a.txt" "hello\n";
      commit t "first";
      let c = head_commit t in
      List.is_empty (Commit.parents c)
      && String.equal (Commit.message c) "first"
      && Refs.branch_exists t.refs "main")

let%test "commit keeps HEAD on the same branch" =
  with_repo (fun t ->
      write_file t "a.txt" "x";
      commit t "first";
      String.equal (Refs.current_branch t.refs) "main")

let%test "second commit has the first as its only parent" =
  with_repo (fun t ->
      write_file t "a.txt" "one";
      commit t "first";
      let first = Refs.get_head_commit t.refs in
      write_file t "a.txt" "two";
      commit t "second";
      List.equal Hash.equal
        (Commit.parents (head_commit t))
        (Option.to_list first))

let%test "commit stores each file as a blob in the tree" =
  with_repo (fun t ->
      write_file t "a.txt" "alpha";
      write_file t "b.txt" "beta";
      commit t "files";
      let tree = head_tree t in
      List.equal String.equal (child_names tree) [ "a.txt"; "b.txt" ]
      && String.equal (read_blob t (find_child tree "a.txt").hash) "alpha"
      && String.equal (read_blob t (find_child tree "b.txt").hash) "beta")

let%test "commit lists tree entries sorted by name" =
  with_repo (fun t ->
      List.iter [ "c"; "a"; "b" ] ~f:(fun n -> write_file t n n);
      commit t "sorted";
      List.equal String.equal (child_names (head_tree t)) [ "a"; "b"; "c" ])

let%test "commit does not snapshot .nit" =
  with_repo (fun t ->
      write_file t "a.txt" "x";
      commit t "no nit";
      not (List.mem (child_names (head_tree t)) dir_name ~equal:String.equal))

let%test "commit stores subdirectories as nested trees" =
  with_repo (fun t ->
      write_file t "src/main.ml" "let () = ()";
      write_file t "top.txt" "top";
      commit t "nested";
      let src = find_child (head_tree t) "src" in
      let sub = read_tree t src.hash in
      Tree.equal_mode src.mode Tree.Directory
      && List.equal String.equal (child_names sub) [ "main.ml" ]
      && String.equal
           (read_blob t (find_child sub "main.ml").hash)
           "let () = ()")

let%test "commit records executable files as Executable" =
  with_repo (fun t ->
      write_file t "run.sh" ~perm:0o755 "#!/bin/sh";
      write_file t "plain.txt" "x";
      commit t "modes";
      let tree = head_tree t in
      Tree.equal_mode (find_child tree "run.sh").mode Tree.Executable
      && Tree.equal_mode (find_child tree "plain.txt").mode Tree.File)

let%test "commit of an empty working directory uses the empty tree" =
  with_repo (fun t ->
      commit t "empty";
      List.is_empty (Tree.children (head_tree t)))

let%test "unchanged contents give the same tree hash" =
  with_repo (fun t ->
      write_file t "a.txt" "same";
      commit t "one";
      let tree1 = Commit.tree (head_commit t) in
      commit t "two";
      Hash.equal tree1 (Commit.tree (head_commit t)))

let%test "changing a file changes the tree hash" =
  with_repo (fun t ->
      write_file t "a.txt" "before";
      commit t "one";
      let tree1 = Commit.tree (head_commit t) in
      write_file t "a.txt" "after";
      commit t "two";
      not (Hash.equal tree1 (Commit.tree (head_commit t))))

let%test "commit only moves the current branch" =
  with_repo (fun t ->
      write_file t "a.txt" "x";
      commit t "base";
      branch t "feature";
      let base = Refs.get_head_commit t.refs in
      switch t "feature";
      write_file t "a.txt" "y";
      commit t "on feature";
      hash_opt_equal (Refs.get_branch_tip t.refs "main") base
      && not (hash_opt_equal (Refs.get_branch_tip t.refs "feature") base))

let%test "commit on a switched-to branch has that branch's tip as parent" =
  with_repo (fun t ->
      write_file t "a.txt" "x";
      commit t "base";
      let base = Option.value_exn (Refs.get_head_commit t.refs) in
      branch t "feature";
      switch t "feature";
      commit t "on feature";
      List.equal Hash.equal (Commit.parents (head_commit t)) [ base ])

