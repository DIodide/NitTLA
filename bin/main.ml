open Core
open Nit

(* Only init creates a repo; every other command needs one to exist already. *)
let open_repo cwd = Repo.find cwd

(* verify replays the existing repo's history, so it needs the repo's root. *)
let verify cwd =
  match Verify.run (Repo.root (open_repo cwd)) with
  | None ->
      eprintf "Commit history unreachable under NitMVP.\n";
      exit 2
  | Some actions ->
      printf "Commit history reachable with witness:\nnit init\n";
      List.iter actions ~f:(fun a -> printf "nit %s\n" (Verify.command a))

let run cwd = function
  | [ "verify" ] -> verify cwd
  | [ "init" ] -> ignore (Repo.init cwd : Repo.t)
  | [ "commit"; "-m"; msg ] -> Repo.commit (open_repo cwd) msg
  | [ "branch"; name ] -> Repo.branch (open_repo cwd) name
  | [ "switch"; name ] -> Repo.switch (open_repo cwd) name
  | [ "merge"; name ] -> Repo.merge (open_repo cwd) name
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
