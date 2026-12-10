module NithHash = Hash
open Core
module Hash = NithHash

type t = { head_file_path : string; ref_branches_dir : string }

let create (nit_base_path : string) : t =
  {
    head_file_path = Filename.concat nit_base_path "HEAD";
    ref_branches_dir =
      Filename.concat (Filename.concat nit_base_path "refs") "heads";
  }

let list_branches (t : t) : string list = Sys_unix.ls_dir t.ref_branches_dir

let valid_branch_name (branch_name : string) : bool =
  match branch_name with
  | "" | "." | ".." -> false
  | _ -> not (String.exists branch_name ~f:(fun c -> Char.equal c '/'))

let clean_branch_name (branch_name : string) : string option =
  match valid_branch_name branch_name with
  | false -> None
  | true -> Some (String.substr_replace_all branch_name ~pattern:" " ~with_:"-")

let branch_exists (t : t) (branch : string) : bool =
  List.exists (list_branches t) ~f:(fun b -> String.equal b branch)

let current_branch (t : t) : string =
  let head_contents = In_channel.read_all t.head_file_path in
  match String.lsplit2 head_contents ~on:' ' with
  | Some (_, head_branch) -> String.strip head_branch
  | None -> failwith "Invalid HEAD file"

let set_head (t : t) (branch : string) : unit =
  match clean_branch_name branch with
  | Some b -> Out_channel.write_all t.head_file_path ~data:("ref: " ^ b)
  | None -> raise_s [%message "branch is an invalid name" (branch : string)]

let get_branch_tip (t : t) (branch : string) : Hash.t option =
  if not (branch_exists t branch) then None
  else
    Some
      (Hash.of_string
         (In_channel.read_all (Filename.concat t.ref_branches_dir branch)
         |> String.strip))

let get_head_commit (t : t) : Hash.t option =
  get_branch_tip t (current_branch t)

let set_branch (t : t) (branch : string) (hash : Hash.t) : unit =
  match clean_branch_name branch with
  | Some b ->
      Out_channel.write_all
        (Filename.concat t.ref_branches_dir b)
        ~data:(Hash.to_string hash)
  | None -> raise_s [%message "branch is an invalid name" (branch : string)]

(* Testing *)

(* Removes [path] and everything under it. *)
let rec remove_tree (path : string) : unit =
  if Sys_unix.is_directory_exn path then (
    List.iter (Sys_unix.ls_dir path) ~f:(fun name ->
        remove_tree (Filename.concat path name));
    Core_unix.rmdir path)
  else Sys_unix.remove path

(* Each test gets its own fresh nit directory containing an empty
   refs/heads, removed afterwards. *)
let with_refs (f : t -> bool) : bool =
  let dir =
    Core_unix.mkdtemp (Filename.concat Filename.temp_dir_name "nit-refs")
  in
  Exn.protect
    ~f:(fun () ->
      let t = create dir in
      Core_unix.mkdir_p t.ref_branches_dir;
      f t)
    ~finally:(fun () -> remove_tree dir)

let write_head (t : t) (data : string) : unit =
  Out_channel.write_all t.head_file_path ~data

let read_head (t : t) : string = In_channel.read_all t.head_file_path

let write_ref (t : t) (branch : string) (data : string) : unit =
  Out_channel.write_all (Filename.concat t.ref_branches_dir branch) ~data

let h1 = Hash.of_contents "first"
let h2 = Hash.of_contents "second"

let hash_opt_equal (a : Hash.t option) (b : Hash.t option) : bool =
  Option.equal Hash.equal a b

let raises (f : unit -> unit) : bool =
  match f () with () -> false | exception _ -> true

let sorted (l : string list) : string list = List.sort l ~compare:String.compare

(* create *)

let%test "create puts HEAD and refs/heads under the base path" =
  let t = create "/base/.git" in
  String.equal t.head_file_path "/base/.git/HEAD"
  && String.equal t.ref_branches_dir "/base/.git/refs/heads"

(* current_branch *)

let%test "current_branch reads the branch from HEAD" =
  with_refs (fun t ->
      write_head t "ref: main";
      String.equal (current_branch t) "main")

let%test "current_branch ignores a trailing newline in HEAD" =
  with_refs (fun t ->
      write_head t "ref: feature\n";
      String.equal (current_branch t) "feature")

let%test "current_branch fails on a HEAD with no separator" =
  with_refs (fun t ->
      write_head t "garbage";
      raises (fun () -> ignore (current_branch t : string)))

let%test "current_branch fails when HEAD is missing" =
  with_refs (fun t -> raises (fun () -> ignore (current_branch t : string)))

(* set_head *)

let%test "set_head writes a symbolic ref to HEAD" =
  with_refs (fun t ->
      set_head t "main";
      String.equal (read_head t) "ref: main")

let%test "set_head then current_branch round trips" =
  with_refs (fun t ->
      set_head t "dev";
      String.equal (current_branch t) "dev")

let%test "set_head overwrites the previous HEAD" =
  with_refs (fun t ->
      set_head t "main";
      set_head t "dev";
      String.equal (current_branch t) "dev")

let%test "set_head replaces spaces with dashes" =
  with_refs (fun t ->
      set_head t "my branch";
      String.equal (current_branch t) "my-branch")

let%test "set_head rejects the empty name" =
  with_refs (fun t -> raises (fun () -> set_head t ""))

let%test "set_head rejects ." = with_refs (fun t -> raises (fun () -> set_head t "."))

let%test "set_head rejects .." =
  with_refs (fun t -> raises (fun () -> set_head t ".."))

let%test "set_head rejects names containing a slash" =
  with_refs (fun t -> raises (fun () -> set_head t "a/b"))

let%test "set_head on a rejected name leaves HEAD unchanged" =
  with_refs (fun t ->
      write_head t "ref: main";
      ignore (raises (fun () -> set_head t "") : bool);
      String.equal (read_head t) "ref: main")

(* set_branch / get_branch_tip *)

let%test "set_branch then get_branch_tip round trips" =
  with_refs (fun t ->
      set_branch t "main" h1;
      hash_opt_equal (get_branch_tip t "main") (Some h1))

let%test "set_branch writes the hash to refs/heads/<branch>" =
  with_refs (fun t ->
      set_branch t "main" h1;
      String.equal
        (In_channel.read_all (Filename.concat t.ref_branches_dir "main"))
        (Hash.to_string h1))

let%test "set_branch overwrites the previous tip" =
  with_refs (fun t ->
      set_branch t "main" h1;
      set_branch t "main" h2;
      hash_opt_equal (get_branch_tip t "main") (Some h2))

let%test "set_branch on one branch leaves others alone" =
  with_refs (fun t ->
      set_branch t "main" h1;
      set_branch t "dev" h2;
      hash_opt_equal (get_branch_tip t "main") (Some h1)
      && hash_opt_equal (get_branch_tip t "dev") (Some h2))

let%test "set_branch replaces spaces with dashes" =
  with_refs (fun t ->
      set_branch t "my branch" h1;
      hash_opt_equal (get_branch_tip t "my-branch") (Some h1))

let%test "set_branch rejects the empty name" =
  with_refs (fun t -> raises (fun () -> set_branch t "" h1))

let%test "set_branch rejects .." =
  with_refs (fun t -> raises (fun () -> set_branch t ".." h1))

let%test "set_branch rejects names containing a slash" =
  with_refs (fun t -> raises (fun () -> set_branch t "a/b" h1))

let%test "get_branch_tip of a missing branch is None" =
  with_refs (fun t -> Option.is_none (get_branch_tip t "nope"))

let%test "get_branch_tip strips a trailing newline from the ref file" =
  with_refs (fun t ->
      write_ref t "main" (Hash.to_string h1 ^ "\n");
      hash_opt_equal (get_branch_tip t "main") (Some h1))

(* branch_exists / list_branches *)

let%test "list_branches is empty in a fresh repo" =
  with_refs (fun t -> List.is_empty (list_branches t))

let%test "list_branches lists every branch that was set" =
  with_refs (fun t ->
      set_branch t "main" h1;
      set_branch t "dev" h1;
      set_branch t "feature" h2;
      List.equal String.equal
        (sorted (list_branches t))
        [ "dev"; "feature"; "main" ])

let%test "list_branches does not duplicate a branch set twice" =
  with_refs (fun t ->
      set_branch t "main" h1;
      set_branch t "main" h2;
      List.equal String.equal (list_branches t) [ "main" ])

let%test "branch_exists is false before set_branch and true after" =
  with_refs (fun t ->
      let before = branch_exists t "main" in
      set_branch t "main" h1;
      (not before) && branch_exists t "main")

let%test "branch_exists does not match a prefix" =
  with_refs (fun t ->
      set_branch t "main" h1;
      not (branch_exists t "mai"))

(* get_head_commit *)

let%test "get_head_commit is None when the HEAD branch has no commits" =
  with_refs (fun t ->
      set_head t "main";
      Option.is_none (get_head_commit t))

let%test "get_head_commit is the tip of the HEAD branch" =
  with_refs (fun t ->
      set_head t "main";
      set_branch t "main" h1;
      set_branch t "dev" h2;
      hash_opt_equal (get_head_commit t) (Some h1))

let%test "get_head_commit follows set_head to another branch" =
  with_refs (fun t ->
      set_branch t "main" h1;
      set_branch t "dev" h2;
      set_head t "main";
      set_head t "dev";
      hash_opt_equal (get_head_commit t) (Some h2))

let%test "get_head_commit sees a new tip after set_branch" =
  with_refs (fun t ->
      set_head t "main";
      set_branch t "main" h1;
      set_branch t "main" h2;
      hash_opt_equal (get_head_commit t) (Some h2))
