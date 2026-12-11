module Nit_hash = Hash
open Core
module Hash = Nit_hash

type t = { root : string; store : Store.t; refs : Refs.t }

let init (root : string) : t =
  let nit_base_dir = Filename.concat root ".git" in
  {
    root = root;
    store = Store.create (Filename.concat nit_base_dir "objects");
    refs = Refs.create nit_base_dir;
  }

let commit (t : t) (msg : string) : unit =
  let branch = Refs.current_branch t.refs in
  let parents = Option.to_list (Refs.get_branch_tip t.refs branch) in
  let rec write_tree (dir : string) : Hash.t =
    let children =
      Sys_unix.ls_dir dir
      |> List.filter ~f:(fun name -> not (String.equal name ".git"))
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
