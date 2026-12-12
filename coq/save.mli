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

val save_vo_with :
     ?out_vo:string
  -> ?out_glob:string
  -> token:Limits.Token.t
  -> st:State.t
  -> ldir:Names.DirPath.t
  -> in_file:string
  -> unit
  -> (save_result, Loc.t) Protect.E.t

val save_vo :
     token:Limits.Token.t
  -> st:State.t
  -> ldir:Names.DirPath.t
  -> in_file:string
  -> (unit, Loc.t) Protect.E.t
