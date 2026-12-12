(************************************************************************)
(* Copyright 2019 MINES ParisTech -- Dual License LGPL 2.1+ / GPL3+     *)
(* Copyright 2019-2024 Inria      -- Dual License LGPL 2.1+ / GPL3+     *)
(* Copyright 2024-2025 Emilio J. Gallego Arias -- LGPL 2.1+ / GPL3+     *)
(* Copyright 2025      CNRS                    -- LGPL 2.1+ / GPL3+     *)
(* Written by: Emilio J. Gallego Arias & coq-lsp contributors           *)
(************************************************************************)
(* Rocq Language Server Protocol: Rocq Save .vo API                     *)
(************************************************************************)

type dep_info =
  { dirpath : string
  ; path : string
  ; digest : string
  }

type save_result =
  { vo : string
  ; glob : string option
  ; ldir : string
  ; deps : dep_info list
  }

(* Taken from sertop / Coq *)
let ensure_no_pending_proofs ~in_file ~st =
  match st.Vernacstate.interp.lemmas with
  | Some lemmas ->
    let pfs = Vernacstate.LemmaStack.get_all_proof_names lemmas in
    CErrors.user_err
      Pp.(
        str "There are pending proofs in file "
        ++ str in_file ++ str ": "
        ++ (pfs |> List.rev |> prlist_with_sep pr_comma Names.Id.print)
        ++ str ".")
  | None ->
    let pm = st.Vernacstate.interp.program in
    let what_for = Pp.str ("file " ^ in_file) in
    NeList.iter
      (fun pm -> Declare.Obls.check_solved_obligations ~what_for ~pm)
      pm

let ensure_out_dir file =
  let rec mkdir_p dir =
    if not (Sys.file_exists dir) then (
      mkdir_p (Filename.dirname dir);
      Unix.mkdir dir 0o755)
  in
  mkdir_p (Filename.dirname file)

let collect_loaded_deps () : dep_info list =
  let dps = Library.loaded_libraries () in
  List.filter_map
    (fun dp ->
      match Loadpath.locate_absolute_library dp with
      | Ok path when Sys.file_exists path ->
        let digest = Digest.to_hex (Digest.file path) in
        Some { dirpath = Names.DirPath.to_string dp; path; digest }
      | _ -> None)
    dps

let write_minimal_glob ~in_file ~ldir ~out_glob =
  ensure_out_dir out_glob;
  let tmp_glob = Printf.sprintf "%s.tmp.%d" out_glob (Unix.getpid ()) in
  let digest_str =
    if Sys.file_exists in_file then Digest.to_hex (Digest.file in_file)
    else "NO"
  in
  let oc = open_out_bin tmp_glob in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      Printf.fprintf oc "DIGEST %s\nF%s\n" digest_str
        (Names.DirPath.to_string ldir));
  Unix.rename tmp_glob out_glob

let save_vo_impl ?out_vo ?out_glob ~st ~ldir in_file =
  let st = State.to_coq st in
  let () = ensure_no_pending_proofs ~in_file ~st in
  let out_vo =
    match out_vo with
    | Some f -> f
    | None -> Filename.(remove_extension in_file) ^ ".vo"
  in
  let output_native_objects = false in
  let todo_proofs = Library.ProofsTodoNone in
  let () = ensure_out_dir out_vo in
  (* Library.save_library_to asserts Filename.check_suffix f ".vo" *)
  let tmp_vo = Printf.sprintf "%s.tmp.%d.vo" out_vo (Unix.getpid ()) in
  Fun.protect
    ~finally:(fun () ->
      if Sys.file_exists tmp_vo then try Sys.remove tmp_vo with _ -> ())
    (fun () ->
      Library.save_library_to todo_proofs ~output_native_objects ldir tmp_vo;
      Unix.rename tmp_vo out_vo);
  Option.iter (fun g -> write_minimal_glob ~in_file ~ldir ~out_glob:g) out_glob;
  let deps = collect_loaded_deps () in
  { vo = out_vo
  ; glob = out_glob
  ; ldir = Names.DirPath.to_string ldir
  ; deps
  }

let save_vo_with ?out_vo ?out_glob ~token ~st ~ldir ~in_file () =
  Protect.eval ~token ~f:(save_vo_impl ?out_vo ?out_glob ~st ~ldir) in_file

let save_vo ~token ~st ~ldir ~in_file =
  save_vo_with ~token ~st ~ldir ~in_file ()
  |> Protect.E.map ~f:(fun _ -> ())
