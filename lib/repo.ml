module Nit_hash = Hash
open Core
module Hash = Nit_hash

type t = { root : string; store : Store.t; refs : Refs.t }

let dir_name = ".nit"

let init (root : string) : t =
  let nit_base_dir = Filename.concat root dir_name in
  let objects_dir = Filename.concat nit_base_dir "objects" in
  Core_unix.mkdir_p objects_dir;
  Core_unix.mkdir_p
    (Filename.concat (Filename.concat nit_base_dir "refs") "heads");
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
                 ( mode,
                   Or_error.ok_exn
                     (Store.write t.store (Objects.Blob (Blob.create contents)))
                 )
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
  if branch_exists then Refs.set_head t.refs branch
  else failwith "branch does not exist"

let branch (t : t) (branch : string) : unit =
  let branch_exists = Refs.branch_exists t.refs branch in
  if branch_exists then ()
  else
    match Refs.get_head_commit t.refs with
    | Some h -> Refs.set_branch t.refs branch h
    | None -> failwith "no commits yet"

(* White-box tests that inspect private record fields *)

let rec remove_tree (path : string) : unit =
  if Sys_unix.is_directory_exn path then (
    List.iter (Sys_unix.ls_dir path) ~f:(fun name ->
        remove_tree (Filename.concat path name));
    Core_unix.rmdir path)
  else Sys_unix.remove path

let with_tmp_dir (f : string -> bool) : bool =
  let dir =
    Core_unix.mkdtemp (Filename.concat Filename.temp_dir_name "nit-repo")
  in
  Exn.protect ~f:(fun () -> f dir) ~finally:(fun () -> remove_tree dir)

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
