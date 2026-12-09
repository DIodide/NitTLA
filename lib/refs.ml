type t = {
  head_file_path : string;
  ref_branches_dir : string;
}

type hash = string

let create (_ : string) : t = failwith "TODO"
let current_branch (_ : t) : string = failwith "TODO"
let set_head (_ : t) (_ : string) : unit = failwith "TODO"
let get_branch_tip (_ : t) (_ : string) : hash option = failwith "TODO"
let get_head_commit (_ : t) : hash option = failwith "TODO"
let set_branch (_ : t) (_ : string) (_ : hash) : unit = failwith "TODO"
let branch_exists (_ : t) (_ : string) : bool = failwith "TODO"
let list_branches (_ : t) : string list = failwith "TODO"
