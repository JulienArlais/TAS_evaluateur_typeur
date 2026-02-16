type pterm = 
    Var of string
  | App of pterm * pterm
  | Abs of string * pterm
  | N of int
  | Add of pterm * pterm 

  | Sub of pterm * pterm
  | List of pterm list
  | Cons of pterm * pterm
  | Head of pterm
  | Tail of pterm
  | IfZ of pterm * pterm * pterm (* if zero *)
  | IfE of pterm * pterm * pterm (* if empty *)
  | PtFix of string * pterm      (* Point fixe *)
  | Let of string * pterm * pterm
 
type ptype =
    VarT of string
  | Arr of ptype * ptype
  | Nat
  | ListT of ptype
  | Forall of string * ptype
