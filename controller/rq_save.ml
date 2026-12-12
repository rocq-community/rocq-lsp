(*************************************************************************)
(* Copyright 2015-2019 MINES ParisTech -- Dual License LGPL 2.1+ / GPL3+ *)
(* Copyright 2019-2024 Inria           -- Dual License LGPL 2.1+ / GPL3+ *)
(* Copyright 2024-2025 Emilio J. Gallego Arias  -- LGPL 2.1+ / GPL3+     *)
(* Copyright 2025      CNRS                     -- LGPL 2.1+ / GPL3+     *)
(* Written by: Emilio J. Gallego Arias & coq-lsp contributors            *)
(*************************************************************************)
(* Rocq Language Server Protocol: Save .vo Request                       *)
(*************************************************************************)

let dep_to_yojson ({ dirpath; path; digest } : Coq.Save.dep_info) :
    Yojson.Safe.t =
  `Assoc
    [ ("dirpath", `String dirpath)
    ; ("path", `String path)
    ; ("digest", `String digest)
    ]

let result_to_yojson ({ vo; glob; ldir; deps } : Coq.Save.save_result) :
    Yojson.Safe.t =
  `Assoc
    [ ("vo", `String vo)
    ; ("glob", match glob with Some g -> `String g | None -> `Null)
    ; ("ldir", `String ldir)
    ; ("deps", `List (List.map dep_to_yojson deps))
    ]

let request ?(allow_errors = false) ?out_vo ?out_glob ?(return_meta = false) ()
    ~token ~doc =
  let open Coq.Protect.E.O in
  let lines = Fleche.Doc.lines doc in
  let f () =
    let+ res = Fleche.Doc.save_with ~allow_errors ?out_vo ?out_glob ~token ~doc () in
    let payload =
      if return_meta || Stdlib.Option.is_some out_vo || Stdlib.Option.is_some out_glob then
        result_to_yojson res
      else `Null
    in
    Ok payload
  in
  Request.R.of_execution ~lines ~name:"save" ~f ()
