module Nit_hash = Hash
open Core
module Hash = Nit_hash

let read_tree (store : Store.t) (h : Hash.t) : Tree.t =
  match Or_error.ok_exn (Store.read store h) with
  | Objects.Tree tree -> tree
  | _ -> failwith "expected tree"

let rec remove_tree (path : string) : unit =
  if Sys_unix.is_directory_exn path then (
    List.iter (Sys_unix.ls_dir path) ~f:(fun name ->
        remove_tree (Filename.concat path name));
    Core_unix.rmdir path)
  else Sys_unix.remove path

(* Names the working directory never tracks: the repo's own folder, and .git so
   using Nit inside a git checkout can't snapshot or overwrite git's data. *)
let is_ignored ~(ignore_dir : string) (name : string) : bool =
  String.equal name ignore_dir || String.equal name ".git"

(* Walks [root] bottom-up, turning files into blobs and directories into trees.
   [store_object] decides what happens to each object and returns its hash. *)
let build_tree ~(root : string) ~(ignore_dir : string)
    ~(store_object : Objects.t -> Hash.t) : Hash.t =
  let rec write_tree (dir : string) : Hash.t =
    let children =
      Sys_unix.ls_dir dir
      |> List.filter ~f:(fun name -> not (is_ignored ~ignore_dir name))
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
              (mode, store_object (Objects.Blob (Blob.create contents)))
          in
          ({ mode; name; hash } : Tree.node))
    in
    store_object (Objects.Tree (Tree.create children))
  in
  write_tree root

let snapshot ~(root : string) ~(ignore_dir : string) (store : Store.t) : Hash.t
    =
  build_tree ~root ~ignore_dir ~store_object:(fun obj ->
      Or_error.ok_exn (Store.write store obj))

(* Hashes an object without writing it. Store.write hashes the same bytes, so
   this gives the same hash [snapshot] would. *)
let hash_only (obj : Objects.t) : Hash.t =
  Hash.of_contents (Objects.serialize obj)

let has_unsaved_changes ~(root : string) ~(ignore_dir : string)
    ~(committed : Hash.t option) : bool =
  let current = build_tree ~root ~ignore_dir ~store_object:hash_only in
  (* No commit yet: compare against the empty tree, so any file is a change. *)
  let committed =
    Option.value committed ~default:(hash_only (Objects.Tree (Tree.create [])))
  in
  not (Hash.equal current committed)

let checkout ~(root : string) ~(ignore_dir : string) (store : Store.t)
    (tree_hash : Hash.t) : unit =
  Sys_unix.ls_dir root
  |> List.filter ~f:(fun name -> not (is_ignored ~ignore_dir name))
  |> List.iter ~f:(fun name -> remove_tree (Filename.concat root name));
  let rec write_dir dir hash =
    List.iter
      (Tree.children (read_tree store hash))
      ~f:(fun ({ mode; name; hash } : Tree.node) ->
        let path = Filename.concat dir name in
        match mode with
        | Tree.Directory ->
            Core_unix.mkdir_p path;
            write_dir path hash
        | Tree.File | Tree.Executable -> (
            match Or_error.ok_exn (Store.read store hash) with
            | Objects.Blob blob ->
                Out_channel.write_all path ~data:(Blob.contents blob);
                if Tree.equal_mode mode Tree.Executable then
                  Core_unix.chmod path ~perm:0o755
            | _ -> failwith "expected blob"))
  in
  write_dir root tree_hash

let merge_trees (store : Store.t) ~(base : Hash.t option)
    ~(ours : Hash.t option) ~(theirs : Hash.t option) : Hash.t =
  let entries = function
    | None -> String.Map.empty
    | Some h ->
        read_tree store h |> Tree.children
        |> List.map ~f:(fun (n : Tree.node) -> (n.name, n))
        |> String.Map.of_alist_exn
  in
  let same =
    Option.equal (fun (a : Tree.node) (b : Tree.node) ->
        Tree.equal_mode a.mode b.mode && Hash.equal a.hash b.hash)
  in
  let dir_hash = function
    | Some ({ Tree.mode = Directory; hash; _ } : Tree.node) -> Some hash
    | _ -> None
  in
  let rec merge ~prefix ~base ~ours ~theirs =
    let bm, om, tm = (entries base, entries ours, entries theirs) in
    let names =
      List.concat_map [ bm; om; tm ] ~f:Map.keys
      |> List.dedup_and_sort ~compare:String.compare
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
                merge ~prefix:path ~base:(dir_hash b) ~ours:(Some oh)
                  ~theirs:(Some th)
              in
              Some { Tree.mode = Directory; name; hash }
          | _ -> failwith ("merge conflict: " ^ path))
    in
    Or_error.ok_exn (Store.write store (Objects.Tree (Tree.create children)))
  in
  merge ~prefix:"" ~base ~ours ~theirs
