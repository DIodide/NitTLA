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

let merge (t : t) (other_branch : string) : unit =
  let read_commit (h : Hash.t) : Commit.t =
    match Or_error.ok_exn (Store.read t.store h) with
    | Objects.Commit c -> c
    | _ -> failwith "expected commit"
  in
  let read_tree (h : Hash.t) : Tree.t =
    match Or_error.ok_exn (Store.read t.store h) with
    | Objects.Tree tree -> tree
    | _ -> failwith "expected tree"
  in
  let checkout_tree (tree_hash : Hash.t) : unit =
    let rec rm path =
      if Sys_unix.is_directory_exn path then (
        List.iter (Sys_unix.ls_dir path) ~f:(fun name ->
            rm (Filename.concat path name));
        Core_unix.rmdir path)
      else Sys_unix.remove path
    in
    Sys_unix.ls_dir t.root
    |> List.filter ~f:(fun name -> not (String.equal name dir_name))
    |> List.iter ~f:(fun name -> rm (Filename.concat t.root name));
    let rec write_dir dir hash =
      List.iter
        (Tree.children (read_tree hash))
        ~f:(fun ({ mode; name; hash } : Tree.node) ->
          let path = Filename.concat dir name in
          match mode with
          | Tree.Directory ->
              Core_unix.mkdir_p path;
              write_dir path hash
          | Tree.File | Tree.Executable -> (
              match Or_error.ok_exn (Store.read t.store hash) with
              | Objects.Blob blob ->
                  Out_channel.write_all path ~data:(Blob.contents blob);
                  if Tree.equal_mode mode Tree.Executable then
                    Core_unix.chmod path ~perm:0o755
              | _ -> failwith "expected blob"))
    in
    write_dir t.root tree_hash
  in
  let ancestors (h : Hash.t) : String.Set.t =
    let rec walk seen = function
      | [] -> seen
      | cur :: rest ->
          let key = Hash.to_string cur in
          if Set.mem seen key then walk seen rest
          else
            walk (Set.add seen key) (Commit.parents (read_commit cur) @ rest)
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
          else
            bfs (Set.add seen key) (rest @ Commit.parents (read_commit cur))
    in
    bfs String.Set.empty [ ours ]
  in
  let rec merge_trees ~prefix ~base ~ours ~theirs : Hash.t =
    let entries = function
      | None -> String.Map.empty
      | Some h ->
          read_tree h |> Tree.children
          |> List.map ~f:(fun (n : Tree.node) -> (n.name, n))
          |> String.Map.of_alist_exn
    in
    let bm, om, tm = (entries base, entries ours, entries theirs) in
    let names =
      List.concat_map [ bm; om; tm ] ~f:Map.keys
      |> List.dedup_and_sort ~compare:String.compare
    in
    let same =
      Option.equal (fun (a : Tree.node) (b : Tree.node) ->
          Tree.equal_mode a.mode b.mode && Hash.equal a.hash b.hash)
    in
    let dir_hash = function
      | Some ({ Tree.mode = Directory; hash; _ } : Tree.node) -> Some hash
      | _ -> None
    in
    let children =
      List.filter_map names ~f:(fun name ->
          let path =
            if String.is_empty prefix then name else Filename.concat prefix name
          in
          match (Map.find bm name, Map.find om name, Map.find tm name) with
          | _, o, t when same o t -> o
          | b, o, t when same b o -> t
          | b, o, t when same b t -> o
          | ( b,
              Some { mode = Directory; hash = oh; _ },
              Some { mode = Directory; hash = th; _ } ) ->
              let hash =
                merge_trees ~prefix:path ~base:(dir_hash b) ~ours:(Some oh)
                  ~theirs:(Some th)
              in
              Some { Tree.mode = Directory; name; hash }
          | _ -> failwith ("merge conflict: " ^ path))
    in
    Or_error.ok_exn (Store.write t.store (Objects.Tree (Tree.create children)))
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
  if is_ancestor ~ancestor:theirs ~descendant:ours then ()
  else if is_ancestor ~ancestor:ours ~descendant:theirs then (
    let target_tree = Commit.tree (read_commit theirs) in
    Refs.set_branch t.refs head_branch theirs;
    checkout_tree target_tree)
  else
    let tree_of h = Commit.tree (read_commit h) in
    let base = Option.map (merge_base ours theirs) ~f:tree_of in
    let tree =
      merge_trees ~prefix:"" ~base ~ours:(Some (tree_of ours))
        ~theirs:(Some (tree_of theirs))
    in
    let message =
      sprintf "Merge branch '%s' into %s" other_branch head_branch
    in
    let commit = Commit.create ~tree ~parents:[ ours; theirs ] ~message in
    let hash = Or_error.ok_exn (Store.write t.store (Objects.Commit commit)) in
    Refs.set_branch t.refs head_branch hash;
    checkout_tree tree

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
