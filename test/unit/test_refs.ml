open Core
open Test_helpers

(* Each test gets its own fresh nit directory containing an empty
   refs/heads, removed afterwards. *)
let with_refs (f : string -> Refs.t -> bool) : bool =
  with_tmp_dir ~prefix:"nit-refs" (fun dir ->
      Core_unix.mkdir_p (Filename.concat (Filename.concat dir "refs") "heads");
      f dir (Refs.create dir))

let head_path dir = Filename.concat dir "HEAD"
let ref_path dir branch = Filename.concat (Filename.concat (Filename.concat dir "refs") "heads") branch
let write_head dir data = Out_channel.write_all (head_path dir) ~data
let read_head dir = In_channel.read_all (head_path dir)
let write_ref dir branch data = Out_channel.write_all (ref_path dir branch) ~data

(* current_branch *)

let%test "current_branch reads the branch from HEAD" =
  with_refs (fun dir t ->
      write_head dir "ref: main";
      String.equal (Refs.current_branch t) "main")

let%test "current_branch ignores a trailing newline in HEAD" =
  with_refs (fun dir t ->
      write_head dir "ref: feature\n";
      String.equal (Refs.current_branch t) "feature")

let%test "current_branch fails on a HEAD with no separator" =
  with_refs (fun dir t ->
      write_head dir "garbage";
      raises (fun () -> Refs.current_branch t))

let%test "current_branch fails when HEAD is missing" =
  with_refs (fun _ t -> raises (fun () -> Refs.current_branch t))

(* set_head *)

let%test "set_head writes a symbolic ref to HEAD" =
  with_refs (fun dir t ->
      Refs.set_head t "main";
      String.equal (read_head dir) "ref: main")

let%test "set_head then current_branch round trips" =
  with_refs (fun _ t ->
      Refs.set_head t "dev";
      String.equal (Refs.current_branch t) "dev")

let%test "set_head overwrites the previous HEAD" =
  with_refs (fun _ t ->
      Refs.set_head t "main";
      Refs.set_head t "dev";
      String.equal (Refs.current_branch t) "dev")

let%test "set_head replaces spaces with dashes" =
  with_refs (fun _ t ->
      Refs.set_head t "my branch";
      String.equal (Refs.current_branch t) "my-branch")

let%test "set_head rejects the empty name" =
  with_refs (fun _ t -> raises (fun () -> Refs.set_head t ""))

let%test "set_head rejects ." =
  with_refs (fun _ t -> raises (fun () -> Refs.set_head t "."))

let%test "set_head rejects .." =
  with_refs (fun _ t -> raises (fun () -> Refs.set_head t ".."))

let%test "set_head rejects names containing a slash" =
  with_refs (fun _ t -> raises (fun () -> Refs.set_head t "a/b"))

let%test "set_head on a rejected name leaves HEAD unchanged" =
  with_refs (fun dir t ->
      write_head dir "ref: main";
      ignore (raises (fun () -> Refs.set_head t "") : bool);
      String.equal (read_head dir) "ref: main")

(* set_branch / get_branch_tip *)

let%test "set_branch then get_branch_tip round trips" =
  with_refs (fun _ t ->
      Refs.set_branch t "main" h1;
      hash_opt_equal (Refs.get_branch_tip t "main") (Some h1))

let%test "set_branch writes the hash to refs/heads/<branch>" =
  with_refs (fun dir t ->
      Refs.set_branch t "main" h1;
      String.equal (In_channel.read_all (ref_path dir "main")) (Hash.to_string h1))

let%test "set_branch overwrites the previous tip" =
  with_refs (fun _ t ->
      Refs.set_branch t "main" h1;
      Refs.set_branch t "main" h2;
      hash_opt_equal (Refs.get_branch_tip t "main") (Some h2))

let%test "set_branch on one branch leaves others alone" =
  with_refs (fun _ t ->
      Refs.set_branch t "main" h1;
      Refs.set_branch t "dev" h2;
      hash_opt_equal (Refs.get_branch_tip t "main") (Some h1)
      && hash_opt_equal (Refs.get_branch_tip t "dev") (Some h2))

let%test "set_branch replaces spaces with dashes" =
  with_refs (fun _ t ->
      Refs.set_branch t "my branch" h1;
      hash_opt_equal (Refs.get_branch_tip t "my-branch") (Some h1))

let%test "set_branch rejects the empty name" =
  with_refs (fun _ t -> raises (fun () -> Refs.set_branch t "" h1))

let%test "set_branch rejects .." =
  with_refs (fun _ t -> raises (fun () -> Refs.set_branch t ".." h1))

let%test "set_branch rejects names containing a slash" =
  with_refs (fun _ t -> raises (fun () -> Refs.set_branch t "a/b" h1))

let%test "get_branch_tip of a missing branch is None" =
  with_refs (fun _ t -> Option.is_none (Refs.get_branch_tip t "nope"))

let%test "get_branch_tip strips a trailing newline from the ref file" =
  with_refs (fun dir t ->
      write_ref dir "main" (Hash.to_string h1 ^ "\n");
      hash_opt_equal (Refs.get_branch_tip t "main") (Some h1))

(* branch_exists / list_branches *)

let%test "list_branches is empty in a fresh repo" =
  with_refs (fun _ t -> List.is_empty (Refs.list_branches t))

let%test "list_branches lists every branch that was set" =
  with_refs (fun _ t ->
      Refs.set_branch t "main" h1;
      Refs.set_branch t "dev" h1;
      Refs.set_branch t "feature" h2;
      List.equal String.equal
        (sorted (Refs.list_branches t))
        [ "dev"; "feature"; "main" ])

let%test "list_branches does not duplicate a branch set twice" =
  with_refs (fun _ t ->
      Refs.set_branch t "main" h1;
      Refs.set_branch t "main" h2;
      List.equal String.equal (Refs.list_branches t) [ "main" ])

let%test "branch_exists is false before set_branch and true after" =
  with_refs (fun _ t ->
      let before = Refs.branch_exists t "main" in
      Refs.set_branch t "main" h1;
      (not before) && Refs.branch_exists t "main")

let%test "branch_exists does not match a prefix" =
  with_refs (fun _ t ->
      Refs.set_branch t "main" h1;
      not (Refs.branch_exists t "mai"))

(* get_head_commit *)

let%test "get_head_commit is None when the HEAD branch has no commits" =
  with_refs (fun _ t ->
      Refs.set_head t "main";
      Option.is_none (Refs.get_head_commit t))

let%test "get_head_commit is the tip of the HEAD branch" =
  with_refs (fun _ t ->
      Refs.set_head t "main";
      Refs.set_branch t "main" h1;
      Refs.set_branch t "dev" h2;
      hash_opt_equal (Refs.get_head_commit t) (Some h1))

let%test "get_head_commit follows set_head to another branch" =
  with_refs (fun _ t ->
      Refs.set_branch t "main" h1;
      Refs.set_branch t "dev" h2;
      Refs.set_head t "main";
      Refs.set_head t "dev";
      hash_opt_equal (Refs.get_head_commit t) (Some h2))

let%test "get_head_commit sees a new tip after set_branch" =
  with_refs (fun _ t ->
      Refs.set_head t "main";
      Refs.set_branch t "main" h1;
      Refs.set_branch t "main" h2;
      hash_opt_equal (Refs.get_head_commit t) (Some h2))
