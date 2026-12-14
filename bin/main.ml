open Core
open Nit

let open_repo root = Repo.init root

let verify root =
  match Verify.run root with
  | None ->
      eprintf "Commit history unreachable under NitMVP.\n";
      exit 2
  | Some actions ->
      printf
        "Commit history reachable with witness:\n\
         nit init\n";
      List.iter actions ~f:(fun a -> printf "nit %s\n" (Verify.command a))

let run root = function
  | [ "verify" ] -> verify root
  | [ "init" ] ->
      ignore (open_repo root : Repo.t)
      (* run init inside the project Nit should track *)
  | [ "commit"; "-m"; msg ] -> Repo.commit (open_repo root) msg
  | [ "branch"; name ] -> Repo.branch (open_repo root) name
  | [ "switch"; name ] -> Repo.switch (open_repo root) name
  | [ "merge"; name ] -> Repo.merge (open_repo root) name
  | _ ->
      failwith
        "usage: init | commit -m MSG | branch NAME | switch NAME | merge NAME \
         | verify"

let () =
  let cwd = Sys_unix.getcwd () in
  let args = List.tl_exn (Array.to_list (Sys.get_argv ())) in
  try run cwd args with
  | Failure msg ->
      eprintf "nit: %s\n" msg;
      exit 1
  | e ->
      eprintf "nit: unexpected error: %s\n" (Exn.to_string e);
      exit 1
