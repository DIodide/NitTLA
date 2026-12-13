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

(* White-box tests that inspect private internals *)

let%test "create puts HEAD and refs/heads under the base path" =
  let t = create "/base/.nit" in
  String.equal t.head_file_path "/base/.nit/HEAD"
  && String.equal t.ref_branches_dir "/base/.nit/refs/heads"
