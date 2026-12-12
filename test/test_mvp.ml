(* Integration tests for Repo Refs Store *)

open Core
module Hash = Nit.Hash
module Objects = Nit.Objects
module Refs = Nit.Refs
module Repo = Nit.Repo
module Store = Nit.Store

(* ---------- fixtures ---------- *)

let rec remove_tree (path : string) : unit =
  if Sys_unix.is_directory_exn path then (
    List.iter (Sys_unix.ls_dir path) ~f:(fun name ->
        remove_tree (Filename.concat path name));
    Core_unix.rmdir path)
  else Sys_unix.remove path

(* A project on disk plus outside views of its refs and object store, opened
   on the same .git directory that Repo uses. *)
type env = { root : string; repo : Repo.t; refs : Refs.t; store : Store.t }

let git_dir root = Filename.concat root ".git"
let objects_dir root = Filename.concat (git_dir root) "objects"
let heads_dir root = Filename.concat (Filename.concat (git_dir root) "refs") "heads"

(* Repo.init does not create the layout yet, so lay out .git/objects,
   .git/refs/heads and HEAD -> main before opening the repo. *)
let make_env (root : string) : env =
  Core_unix.mkdir_p (objects_dir root);
  Core_unix.mkdir_p (heads_dir root);
  let refs = Refs.create (git_dir root) in
  Refs.set_head refs "main";
  {
    root;
    repo = Repo.init root;
    refs;
    store = Store.create (objects_dir root);
  }

let with_tmp_dir (f : string -> bool) : bool =
  let dir =
    Core_unix.mkdtemp (Filename.concat Filename.temp_dir_name "nit-mvp")
  in
  Exn.protect ~f:(fun () -> f dir) ~finally:(fun () -> remove_tree dir)

let with_env (f : env -> bool) : bool = with_tmp_dir (fun dir -> f (make_env dir))

(* Objects.t is abstract, so objects are built by deserializing. *)
let obj (contents : string) : Objects.t =
  Or_error.ok_exn (Objects.deserialize contents)

let commit_obj ~(tree : string) ~(parents : Hash.t list) ~(message : string) =
  let parents = List.map parents ~f:Hash.to_string |> String.concat ~sep:" " in
  obj
    (sprintf "commit\000((tree %s)(parents(%s))(message %s))" tree parents
       (Sexp.to_string (Sexp.Atom message)))

let write (env : env) (o : Objects.t) : Hash.t =
  Or_error.ok_exn (Store.write env.store o)

(* Stores a commit and moves [branch] to it, as Repo.commit will. *)
let commit_on (env : env) ~(branch : string) ?(parents = []) message : Hash.t =
  let tree = write env (obj "tree\000((children()))") in
  let h =
    write env (commit_obj ~tree:(Hash.to_string tree) ~parents ~message)
  in
  Refs.set_branch env.refs branch h;
  h

let head_object (env : env) : Objects.t option =
  Option.map (Refs.get_head_commit env.refs) ~f:(fun h ->
      Or_error.ok_exn (Store.read env.store h))

let hash_opt_equal a b = Option.equal Hash.equal a b
let obj_opt_equal a b = Option.equal Objects.equal a b

let raises (f : unit -> unit) : bool =
  match f () with () -> false | exception _ -> true

let sorted l = List.sort l ~compare:String.compare

(* ---------- workflows ---------- *)

let%test "branch, switch and diverge, then each branch keeps its own history" =
  with_env (fun env ->
      let root = commit_on env ~branch:"main" "root" in
      Repo.branch env.repo "feature";
      Repo.switch env.repo "feature";
      let feat = commit_on env ~branch:"feature" ~parents:[ root ] "feat" in
      let on_feature = Refs.get_head_commit env.refs in
      Repo.switch env.repo "main";
      hash_opt_equal on_feature (Some feat)
      && hash_opt_equal (Refs.get_head_commit env.refs) (Some root)
      && hash_opt_equal (Refs.get_branch_tip env.refs "feature") (Some feat))

let%test "the HEAD commit can be read back from the store after switch" =
  with_env (fun env ->
      let root = commit_on env ~branch:"main" "root" in
      Repo.branch env.repo "feature";
      Repo.switch env.repo "feature";
      let feat = commit_on env ~branch:"feature" ~parents:[ root ] "feat" in
      let expected = Or_error.ok_exn (Store.read env.store feat) in
      obj_opt_equal (head_object env) (Some expected))

let%test "a commit's parent is the commit the branch was created from" =
  with_env (fun env ->
      let root = commit_on env ~branch:"main" "root" in
      Repo.branch env.repo "feature";
      Repo.switch env.repo "feature";
      let parent = Option.value_exn (Refs.get_head_commit env.refs) in
      let feat = commit_on env ~branch:"feature" ~parents:[ parent ] "feat" in
      Hash.equal parent root
      && Objects.equal
           (Or_error.ok_exn (Store.read env.store feat))
           (commit_obj
              ~tree:
                (Hash.to_string (write env (obj "tree\000((children()))")))
              ~parents:[ root ] ~message:"feat"))

let%test "branches made at different points point at different commits" =
  with_env (fun env ->
      let c1 = commit_on env ~branch:"main" "one" in
      Repo.branch env.repo "at-one";
      let c2 = commit_on env ~branch:"main" ~parents:[ c1 ] "two" in
      Repo.branch env.repo "at-two";
      hash_opt_equal (Refs.get_branch_tip env.refs "at-one") (Some c1)
      && hash_opt_equal (Refs.get_branch_tip env.refs "at-two") (Some c2)
      && List.equal String.equal
           (sorted (Refs.list_branches env.refs))
           [ "at-one"; "at-two"; "main" ])

let%test "branching from a branch other than main" =
  with_env (fun env ->
      let root = commit_on env ~branch:"main" "root" in
      Repo.branch env.repo "dev";
      Repo.switch env.repo "dev";
      let d = commit_on env ~branch:"dev" ~parents:[ root ] "dev work" in
      Repo.branch env.repo "topic";
      Repo.switch env.repo "topic";
      hash_opt_equal (Refs.get_head_commit env.refs) (Some d)
      && hash_opt_equal (Refs.get_branch_tip env.refs "main") (Some root))

(* ---------- failure paths ---------- *)

let%test "branch in a repo with no commits fails and creates nothing" =
  with_env (fun env ->
      raises (fun () -> Repo.branch env.repo "feature")
      && List.is_empty (Refs.list_branches env.refs)
      && String.equal (Refs.current_branch env.refs) "main")

let%test "switch to a missing branch leaves the repo as it was" =
  with_env (fun env ->
      let root = commit_on env ~branch:"main" "root" in
      raises (fun () -> Repo.switch env.repo "nope")
      && String.equal (Refs.current_branch env.refs) "main"
      && hash_opt_equal (Refs.get_head_commit env.refs) (Some root)
      && List.equal String.equal (Refs.list_branches env.refs) [ "main" ])

let%test "branch does not overwrite a branch that already exists" =
  with_env (fun env ->
      let root = commit_on env ~branch:"main" "root" in
      Repo.branch env.repo "feature";
      let _ = commit_on env ~branch:"main" ~parents:[ root ] "later" in
      Repo.branch env.repo "feature";
      hash_opt_equal (Refs.get_branch_tip env.refs "feature") (Some root))

(* ---------- persistence and isolation ---------- *)

let%test "state persists on disk across a fresh init of the same root" =
  with_env (fun env ->
      let root = commit_on env ~branch:"main" "root" in
      Repo.branch env.repo "feature";
      Repo.switch env.repo "feature";
      let reopened = Repo.init env.root in
      Repo.switch reopened "main";
      let refs = Refs.create (git_dir env.root) in
      String.equal (Refs.current_branch refs) "main"
      && hash_opt_equal (Refs.get_branch_tip refs "feature") (Some root)
      && Store.exists (Store.create (objects_dir env.root)) root)

let%test "two repos in different directories do not share refs or objects" =
  with_tmp_dir (fun a ->
      with_tmp_dir (fun b ->
          let ea = make_env a and eb = make_env b in
          let ca = commit_on ea ~branch:"main" "in a" in
          Repo.branch ea.repo "only-in-a";
          (not (Refs.branch_exists eb.refs "only-in-a"))
          && (not (Store.exists eb.store ca))
          && raises (fun () -> Repo.branch eb.repo "x")))

let%test "every object a branch points at is in the store" =
  with_env (fun env ->
      let root = commit_on env ~branch:"main" "root" in
      Repo.branch env.repo "a";
      Repo.switch env.repo "a";
      let _ = commit_on env ~branch:"a" ~parents:[ root ] "on a" in
      Repo.branch env.repo "b";
      List.for_all (Refs.list_branches env.refs) ~f:(fun br ->
          match Refs.get_branch_tip env.refs br with
          | Some h -> Store.exists env.store h
          | None -> false))

(* ---------- end to end with Repo.commit ---------- *)

let write_file (env : env) (rel : string) (data : string) : unit =
  let path = Filename.concat env.root rel in
  Core_unix.mkdir_p (Filename.dirname path);
  Out_channel.write_all path ~data

let read_commit (env : env) (h : Hash.t) : Nit.Commit.t =
  match Or_error.ok_exn (Store.read env.store h) with
  | Commit c -> c
  | Blob _ | Tree _ -> failwith "not a commit"

(* Messages from HEAD back to the root commit, following first parents. *)
let rec history (env : env) (h : Hash.t) : string list =
  let c = read_commit env h in
  Nit.Commit.message c
  :: (match Nit.Commit.parents c with p :: _ -> history env p | [] -> [])

let%test "commit, branch, switch, commit builds separate histories" =
  with_env (fun env ->
      write_file env "README.md" "v1";
      Repo.commit env.repo "init";
      write_file env "README.md" "v2";
      Repo.commit env.repo "update readme";
      Repo.branch env.repo "feature";
      Repo.switch env.repo "feature";
      write_file env "src/feature.ml" "let x = 1";
      Repo.commit env.repo "add feature";
      let tip br = Option.value_exn (Refs.get_branch_tip env.refs br) in
      List.equal String.equal
        (history env (tip "feature"))
        [ "add feature"; "update readme"; "init" ]
      && List.equal String.equal
           (history env (tip "main"))
           [ "update readme"; "init" ])

let%test "every object reachable from a commit is in the store" =
  with_env (fun env ->
      write_file env "a.txt" "a";
      write_file env "dir/b.txt" "b";
      Repo.commit env.repo "snapshot";
      let rec reachable (h : Hash.t) : bool =
        Store.exists env.store h
        &&
        match Or_error.ok_exn (Store.read env.store h) with
        | Commit c -> reachable (Nit.Commit.tree c)
        | Tree t ->
            List.for_all (Nit.Tree.children t) ~f:(fun (n : Nit.Tree.node) ->
                reachable n.hash)
        | Blob _ -> true
      in
      reachable (Option.value_exn (Refs.get_head_commit env.refs)))

let%test "committing identical content on two repos gives the same tree" =
  with_tmp_dir (fun a ->
      with_tmp_dir (fun b ->
          let ea = make_env a and eb = make_env b in
          List.iter [ ea; eb ] ~f:(fun env ->
              write_file env "x.txt" "same";
              write_file env "d/y.txt" "also same";
              Repo.commit env.repo "snap");
          let tree env =
            Nit.Commit.tree
              (read_commit env (Option.value_exn (Refs.get_head_commit env.refs)))
          in
          Hash.equal (tree ea) (tree eb)))
