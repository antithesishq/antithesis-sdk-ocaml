open Ppxlib

let type_constraint expr =
  match expr.pexp_desc with
  | Pexp_constraint (inner, Some ctyp, _) -> Some (inner, ctyp)
  | _ -> None
;;

let tuple_types ctyp =
  match ctyp.ptyp_desc with
  | Ptyp_tuple components -> Some components
  | _ -> None
;;

let ppat_tuple ~loc components =
  { ppat_desc = Ppat_tuple (components, Closed)
  ; ppat_loc = loc
  ; ppat_loc_stack = []
  ; ppat_attributes = []
  }
;;
