open Ast

(* Pretty printer de termes *)
let rec print_term (t : pterm) : string =
  match t with
      Var x -> x
    | App (t1, t2)   -> "(" ^ (print_term t1) ^" "^ (print_term t2) ^ ")"
    | Abs (x, t)     -> "(fun "^ x ^" -> " ^ (print_term t) ^")" 
    | N n            -> string_of_int n
    | Add (t1, t2)   -> "(" ^ (print_term t1) ^" + "^ (print_term t2) ^ ")"

    | Sub (t1, t2)   -> "(" ^ (print_term t1) ^" - "^ (print_term t2) ^ ")"
    | List l         -> "[" ^ (String.concat ", " (List.map print_term l)) ^ "]"
    | Cons(t1, t2)   -> "(" ^ (print_term t1) ^ " :: " ^ (print_term t2) ^ ")"
    | Head t1        -> "(head " ^ (print_term t1) ^ ")"
    | Tail t1        -> "(tail " ^ (print_term t1) ^ ")"
    | IfZ(cond, t_then, t_else) -> "(ifZ " ^ (print_term cond) ^ " then " ^ (print_term t_then) ^ " else " ^ (print_term t_else) ^ ")"
    | IfE(cond, t_then, t_else) -> "(ifE " ^ (print_term cond) ^ " then " ^ (print_term t_then) ^ " else " ^ (print_term t_else) ^ ")"
    | PtFix (x, t1)  -> "(Ptfix "  ^ x ^ " -> " ^ (print_term t1) ^ ")"
    | Let(x, t1, t2) -> "(let " ^ x ^ " = " ^ (print_term t1) ^ " in " ^ (print_term t2) ^ ")"


(* Génère des noms frais de variables de termes *)
let fresh_var (used : string list) (base : string) : string =
  let rec aux n =
    let name = base ^ string_of_int n in
    if List.mem name used then aux (n+1) else name
  in aux 1

(* Alpha-convertit un terme en un terme qui respecte la convention de Barendregt *)
let rec alpha_conversion (term : pterm) : pterm =
  alpha_conversion_aux term (free_vars term)

and alpha_conversion_aux (term : pterm) (used : string list) : pterm =
  match term with
  | Var x -> Var x
  | N n -> N n
  | Add(t1, t2) -> Add(alpha_conversion_aux t1 used, alpha_conversion_aux t2 used)
  | App(t1, t2) -> App(alpha_conversion_aux t1 used, alpha_conversion_aux t2 used)
  | Sub(t1, t2) -> Sub(alpha_conversion_aux t1 used, alpha_conversion_aux t2 used)
  | Cons(t1, t2) -> Cons(alpha_conversion_aux t1 used, alpha_conversion_aux t2 used)
  | Head t -> Head(alpha_conversion_aux t used)
  | Tail t -> Tail(alpha_conversion_aux t used)
  | List l -> List (List.map (fun t -> alpha_conversion_aux t used) l)
  | IfZ(c, t1, t2) -> IfZ(alpha_conversion_aux c used, alpha_conversion_aux t1 used, alpha_conversion_aux t2 used)
  | IfE(c, t1, t2) -> IfE(alpha_conversion_aux c used, alpha_conversion_aux t1 used, alpha_conversion_aux t2 used)
  | PtFix(x, body) ->
      let x' = fresh_var used x in
      let used' = x' :: used in
      PtFix(x', alpha_conversion_aux (rename_var body x x') used')
  | Let(x, t1, t2) ->
      let t1' = alpha_conversion_aux t1 used in
      let x' = fresh_var used x in
      let used' = x' :: used in
      Let(x', t1', alpha_conversion_aux (rename_var t2 x x') used')
  | Abs(x, body) ->
      let x' = fresh_var used x in
      let used' = x' :: used in
      Abs(x', alpha_conversion_aux (rename_var body x x') used')

(* Retourne la liste des variables libres *)
and free_vars (term : pterm) : string list =
  match term with
  | Var x -> [x]
  | N _ -> []
  | App(t1,t2) | Add(t1,t2) | Sub(t1,t2) | Cons(t1,t2) -> 
      (free_vars t1) @ (free_vars t2)
  | List l -> List.concat (List.map free_vars l)
  | Head t1 | Tail t1 -> free_vars t1
  | IfZ(c, t1, t2) | IfE(c, t1, t2) -> 
      (free_vars c) @ (free_vars t1) @ (free_vars t2)
  | Abs(x,body) | PtFix(x, body) -> 
      List.filter (fun y -> y <> x) (free_vars body)
  | Let(x, t1, t2) -> 
      (free_vars t1) @ (List.filter (fun y -> y <> x) (free_vars t2))

(* Substitue une variable x par une variable x' dans un terme *)
and rename_var (term : pterm) (x : string) (x' : string): pterm =
  match term with
  | Var y -> if y = x then Var x' else Var y
  | N n -> N n
  | Add(t1, t2) -> Add(rename_var t1 x x', rename_var t2 x x')
  | App(t1, t2) -> App(rename_var t1 x x', rename_var t2 x x')
  | Sub(t1, t2) -> Sub(rename_var t1 x x', rename_var t2 x x')
  | Cons(t1, t2) -> Cons(rename_var t1 x x', rename_var t2 x x')
  | Head t -> Head(rename_var t x x')
  | Tail t -> Tail(rename_var t x x')
  | List l -> List (List.map (fun t -> rename_var t x x') l)
  | IfZ(c, t1, t2) -> IfZ(rename_var c x x', rename_var t1 x x', rename_var t2 x x')
  | IfE(c, t1, t2) -> IfE(rename_var c x x', rename_var t1 x x', rename_var t2 x x')
  | PtFix(y, body) ->
      if y = x then PtFix(y, body) 
      else PtFix(y, rename_var body x x')
  | Let(y, t1, t2) ->
      let t1' = rename_var t1 x x' in
      if y = x then Let(y, t1', t2)
      else Let(y, t1', rename_var t2 x x')
  | Abs(y, body) ->
      if y = x then Abs(y, body)
      else Abs(y, rename_var body x x')

(* Substitue une un terme t0 x par une variable x' dans un terme *)
let rec substitution_var (term : pterm) (x : string) (t0 : pterm) : pterm =
  match term with
  | Var y        -> if y = x then t0 else Var y
  | N n          -> N n
  | Add(t1, t2)  -> Add(substitution_var t1 x t0, substitution_var t2 x t0)
  | Sub(t1, t2)  -> Sub(substitution_var t1 x t0, substitution_var t2 x t0)
  | App(t1, t2)  -> App(substitution_var t1 x t0, substitution_var t2 x t0)
  | Abs(y, body) ->
      if y = x then Abs(y, body)
      else Abs(y, substitution_var body x t0)
  | List l       -> List (List.map (fun t -> substitution_var t x t0) l)
  | Cons(t1, t2) -> Cons(substitution_var t1 x t0, substitution_var t2 x t0)
  | Head t       -> Head (substitution_var t x t0)
  | Tail t       -> Tail (substitution_var t x t0)
  | IfZ(c, t, e) -> IfZ(substitution_var c x t0, substitution_var t x t0, substitution_var e x t0)
  | IfE(c, t, e) -> IfE(substitution_var c x t0, substitution_var t x t0, substitution_var e x t0)
  | PtFix(y, body) -> 
      if y = x then PtFix(y, body) 
      else PtFix(y, substitution_var body x t0)
  | Let(y, t1, t2) ->
      let t1' = substitution_var t1 x t0 in
      if y = x then Let(y, t1', t2)
      else Let(y, t1', substitution_var t2 x t0)

let rec est_une_valeur (t : pterm) : bool =
  match t with
  | N _               -> true
  | Abs (_, _)        -> true
  | List []           -> true
  | Cons (t1, t2)     -> (est_une_valeur t1) && (est_une_valeur t2)
  | _                 -> false

(* Effectue une étape de réduction *)
let rec etape_eval (term : pterm) : pterm =
  match term with
  | Var x -> Var x
  | N n -> N n
  | Abs (x, body) -> Abs (x, body)
  | Add (t1, t2) ->
      let v1 = etape_eval t1 in
      let v2 = etape_eval t2 in
      (match v1, v2 with
       | N n1, N n2 -> N (n1 + n2)
       | _ -> Add (v1, v2)
      )
  | Sub (t1, t2) ->
      let v1 = etape_eval t1 in
      let v2 = etape_eval t2 in
      (match v1, v2 with
       | N n1, N n2 -> N (n1 - n2)
       | _ -> Sub (v1, v2)
      )
  | App (t1, t2) -> 
      let v1 = etape_eval t1 in
      let v2 = etape_eval t2 in
      (match v1 with
       | Abs (x, body) -> etape_eval (substitution_var body x v2)
       | _ -> App (v1, v2))
  | Let(x, t1, t2) ->
      let v1 = etape_eval t1 in
      etape_eval (substitution_var t2 x v1)
  | PtFix(x, body) ->
      etape_eval (substitution_var body x (PtFix(x, body)))
  | Head t -> 
      let v = etape_eval t in
      (match v with
      | List (h :: _) -> h
      | Cons (h, _) -> h
      | List [] -> raise (Failure "Head sur liste vide")
      | _ -> Head v)
  | Tail t -> 
      let v = etape_eval t in
      (match v with
      | List (_ :: t') -> List t'
      | Cons (_, t') -> t'
      | List [] -> raise (Failure "Tail sur liste vide")
      | _ -> Tail v)
  | Cons(t1, t2) -> (
        let v1 = est_une_valeur t1 in
        let v2 = est_une_valeur t2 in
        if v1 && v2 then term
        else if not v1 then
          let t1' = etape_eval t1 in
          Cons(t1', t2)
        else
          let t2' = etape_eval t2 in
          Cons(t1, t2')
    )
  | IfZ(e, t1, t2) ->
      let v = etape_eval e in (
      match v with
      | N 0 -> etape_eval t1
      | N _ -> etape_eval t2
      | _ -> IfZ(v, t1, t2) )
  | IfE(e,t1,t2) ->
      (match etape_eval e with
      | List [] -> etape_eval t1
      | List (_::_) -> etape_eval t2
      | Cons(_,_) -> etape_eval t2
      | v -> IfE(v, t1, t2))
  | List lst -> List (List.map etape_eval lst)



(* Pretty printer de types *)           
let rec print_type (t : ptype) : string =
  match t with
    VarT x           -> x
  | Arr (t1, t2)     -> "(" ^ (print_type t1) ^" -> "^ (print_type t2) ^")"
  | Nat              -> "Nat" 
  | ListT t         -> "List[" ^ (print_type t) ^ "]"
  | Forall (x, body) -> "∀" ^ x ^ ". " ^ (print_type body)


(* Environnements de typage *) 
type env = (string * ptype) list

(* Listes d'équations *) 
type equa = (ptype * ptype) list

(* générateur de noms frais de variables de types *)
let compteur_var : int ref = ref 0                    

let nouvelle_var () : string = compteur_var := !compteur_var + 1; 
  "T"^(string_of_int !compteur_var)

exception VarPasTrouve

(* Cherche le type d'une variable dans un environnement *)
let rec cherche_type (v : string) (e : env) : ptype =
  match e with
    [] -> raise VarPasTrouve
  | (v1, t1)::q when v1 = v -> t1
  | (_, _):: q -> (cherche_type v q) 

(* vérificateur d'occurence de variables *)  
let rec appartient_type (v : string) (t : ptype) : bool =
  match t with
    VarT v1 when v1 = v -> true
  | Arr (t1, t2) -> (appartient_type v t1) || (appartient_type v t2) 
  | _ -> false

(* Trouve les variables libres dans un type donné T *)
let rec trouve_var_type (ty : ptype) : string list =
  match ty with
  | VarT x -> [x]
  | Arr (t1, t2) -> (trouve_var_type t1) @ (trouve_var_type t2)
  | Nat -> []
  | ListT t -> trouve_var_type t
  | Forall (x, t) -> List.filter (fun y -> y <> x) (trouve_var_type t)

(* Trouve les variables de type libres dans un environnement *)
let trouve_var_env (e : env) : string list =
  List.concat (List.map (fun (_, t) -> trouve_var_type t) e)

(* Ajoute un Forall pour toutes les variables libres dans t qui ne sont pas dans l'environnement e *)
let generalize (e : env) (ty : ptype) : ptype =
  let in_t = trouve_var_type ty in
  let in_e = trouve_var_env e in
  let general_doublons = List.filter (fun x -> not (List.mem x in_e)) in_t in
  let general_unique = 
      List.rev (
        List.fold_left 
          (fun acc x -> 
            if List.mem x acc 
            then acc 
            else x :: acc) 
          [] 
          general_doublons 
      )
    in
    List.fold_left (fun acc_type vs -> Forall (vs, acc_type)) ty general_unique

exception Echec_unif of string

(* Affiche une liste d'équations *)
let print_equations (equas) =
  List.iter (fun (a, b) -> print_endline (print_type a ^ " = " ^ print_type b)) equas

(* Imprime l'environnement de typage *)
let print_env (e : env) : string =
  String.concat "; " (List.map (fun (v, ty) -> v ^ " : " ^ (print_type ty)) e)

(* Type de substitution *)
type subst = (string * ptype) list

(* zipper d'une liste d'équations *)
type equa_zip = equa * equa

(* Génère des équations de typage à partir d'un terme *)  
let rec genere_equa (te : pterm) (ty : ptype) (e : env) : equa =
  match te with 
  Var v -> 
        (try 
          let tv : ptype = cherche_type v e in [(ty, tv)] 
        with VarPasTrouve -> 
          raise (Echec_unif ("Variable '" ^ v ^ "' non trouvée dans l'environnement de typage."))
        )
  | App (t1, t2) -> let nv : string = nouvelle_var () in
                    let eq1 : equa = genere_equa t1 (Arr (VarT nv, ty)) e in
                    let eq2 : equa = genere_equa t2 (VarT nv) e in
                    eq1 @ eq2
  | Abs (x, t)   -> let nv1 : string = nouvelle_var () 
                    and nv2 : string = nouvelle_var () in
                    (ty, Arr (VarT nv1, VarT nv2))::(genere_equa t (VarT nv2) ((x, VarT nv1)::e))  
  | N _ -> [(ty, Nat)]
  | Add (t1, t2) -> let eq1 : equa = genere_equa t1 Nat e in
                    let eq2 : equa = genere_equa t2 Nat e in
                    (ty, Nat)::(eq1 @ eq2)
  | Sub (t1, t2) -> let eq1 : equa = genere_equa t1 Nat e in
                    let eq2 : equa = genere_equa t2 Nat e in
                    (ty, Nat)::(eq1 @ eq2)
  | Cons (head, tail) -> let nv : string = nouvelle_var () in
                    let eq1 = genere_equa head (VarT nv) e in
                    let eq2 = genere_equa tail (ListT (VarT nv)) e in
                    (ty, ListT (VarT nv)) :: (eq1 @ eq2)
  | Head t ->       let nv : string = nouvelle_var () in
                    let eq = genere_equa t (ListT (VarT nv)) e in
                    (ty, VarT nv) :: eq
  | Tail t ->       let nv : string = nouvelle_var () in
                    let eq = genere_equa t (ListT (VarT nv)) e in
                    (ty, ListT (VarT nv)) :: eq
  | PtFix (x, body) -> let nv : string = nouvelle_var () in
                    let eq = genere_equa body (VarT nv) ((x, VarT nv)::e) in
                    (ty, VarT nv) :: eq
  | List l -> 
                    let nv_elem : string = nouvelle_var () in
                    let target_elem_type = VarT nv_elem in
                    let eqs_elements = List.concat (List.map (fun t -> genere_equa t target_elem_type e) l) in
                    (ty, ListT target_elem_type) :: eqs_elements
  | IfZ (cond, then_e, else_e) ->
                    let eq1 = genere_equa cond Nat e in 
                    let eq2 = genere_equa then_e ty e in
                    let eq3 = genere_equa else_e ty e in
                    eq1 @ eq2 @ eq3
  | IfE (cond, then_e, else_e) ->
                    let nv_elem : string = nouvelle_var () in
                    let eq1 = genere_equa cond (ListT (VarT nv_elem)) e in 
                    let eq2 = genere_equa then_e ty e in
                    let eq3 = genere_equa else_e ty e in
                    eq1 @ eq2 @ eq3
  | Let (x, t1, t2) ->
        let t0 = typer t1 e in
        let generalized_t0 = generalize e t0 in
        let new_env = (x, generalized_t0) :: e in
        genere_equa t2 ty new_env
        
and typer (te : pterm) (e : env) : ptype =
  let target_var_name = nouvelle_var () in
  let target_type_var = VarT target_var_name in
  let equations = genere_equa te target_type_var e in
  let initial_equa_zip = ([], equations) in
  let final_type = unification initial_equa_zip target_var_name in
  final_type


(* Résout un système d'équations *) 
and unification (e : equa_zip) (but : string) : ptype = 
  match e with 

  (* Fin de la liste d'équations *)
  | (_, []) -> 
      (try trouve_but (rembobine e) but 
       with VarPasTrouve -> raise (Echec_unif "but pas trouvé"))

  (* Décomposition de l'équation courante *)
  | (e1, (t_left, t_right)::e2) -> 
    match (t_left, t_right) with
    
    (* Types Nat (simples) *)
    | Nat, Nat -> unification (e1, e2) but
    
    (* Types Arr : décomposition *)
    | Arr (a1, b1), Arr (a2, b2) -> 
        unification (e1, (a1, a2)::(b1, b2)::e2) but

    (* Types ListT : décomposition *)
    | ListT t1, ListT t2 -> 
        unification (e1, (t1, t2)::e2) but
    
    (* Types Forall à gauche : Ouverture et Barendregtisation *)
    | Forall(x, t_body), t2 ->
        let nv = nouvelle_var () in
        let t_opened = substitue_type [(x, VarT nv)] t_body in 
        unification (e1, (t_opened, t2)::e2) but
    
    (* Types Forall à droite : Symétrie *)
    | t1, Forall(x, t_body) ->
        let nv = nouvelle_var () in
        let t_opened = substitue_type [(x, VarT nv)] t_body in
        unification (e1, (t1, t_opened)::e2) but
        
    (*Variable de Type VarT : Cas But  *)
    | VarT v1, t2 when v1 = but -> 
        unification ((t_left, t_right)::e1, e2) but
        
    (* Variable de Type VarT vs VarT : substituer l'une par l'autre *)
    | VarT v1, VarT v2 ->
        unification (substitue_type_zip (rembobine (e1,e2)) v2 (VarT v1)) but

    (* Variable de Type VarT à gauche : vérification d'occurence puis substitution *)
    | VarT v1, t2 ->
        if appartient_type v1 t2 
        then raise (Echec_unif ("occurence de "^ v1 ^" dans "^(print_type t2)))
        else unification (substitue_type_zip (rembobine (e1,e2)) v1 t2) but
        
    (* Variable de Type VarT à droite : symétrie *)
    | t1, VarT v2 ->
        if appartient_type v2 t1 
        then raise (Echec_unif ("occurence de "^ v2 ^" dans " ^(print_type t1)))
        else unification (substitue_type_zip (rembobine (e1,e2)) v2 t1) but
  
    | _ -> raise (Echec_unif "Types non reconnus ou non-unifiables")

(* Vérifie si la variable v apparaît dans le type t *)
and occur_check (v : string) (t : ptype) : bool =
  match t with
  | VarT x      -> (x = v)          
  | Arr(t1, t2) -> (occur_check v t1 || occur_check v t2)
  | Nat         -> false
  | ListT t1    -> occur_check v t1
  | Forall(x, body) ->
      if x = v then false else occur_check v body


and substitue_type (s : subst) (t : ptype) : ptype =
  match t with
  | VarT x -> (
      try List.assoc x s
      with Not_found -> VarT x
    )
  | Arr (t1, t2) -> Arr (substitue_type s t1, substitue_type s t2)
  | ListT t' -> ListT (substitue_type s t')
  | Forall (x, t') -> 
      let s_filtered = List.filter (fun (v, _) -> v <> x) s in
      Forall (x, substitue_type s_filtered t')
  | Nat -> Nat

(* Remplace une seule variable v par un type t0 dans type t *)
and substitue_type_single_var (t : ptype) (v : string) (t0 : ptype) : ptype =
  match t with
    VarT v1 when v1 = v -> t0
  | VarT v2      -> VarT v2
  | Arr (t1, t2) -> Arr (substitue_type_single_var t1 v t0, substitue_type_single_var t2 v t0) 
  | Nat          -> Nat 
  | ListT t' -> ListT (substitue_type_single_var t' v t0)
  | Forall (x, body) ->
      if x = v then Forall(x, body)
      else Forall (x, substitue_type_single_var body v t0)


(* remplace une variable par un type dans une liste d'équations *)
and substitue_type_partout (e : equa) (v : string) (t0 : ptype) : equa =
  List.map (fun (x, y) -> (substitue_type_single_var x v t0, substitue_type_single_var y v t0)) e

  
(* rembobine le zipper *)
and rembobine (e : equa_zip) =
  match e with
    ([], _) -> e
  | (c::e1, e2) -> (e1, c::e2)

(* remplace une variable par un type dans un zipper d'équations *)
and substitue_type_zip (e : equa_zip) (v : string) (t0 : ptype) : equa_zip =
  match e with
    (e1, e2) -> (substitue_type_partout e1 v t0, substitue_type_partout e2 v t0)

(* trouve un type associé à une variable dans un zipper d'équation *)
and trouve_but (e : equa_zip) (but : string) = 
  match e with
    (_, []) -> raise VarPasTrouve
  | (_, (VarT v, t)::_) when v = but -> t
  | (_, (t, VarT v)::_) when v = but -> t 
  | (e1, c::e2) -> trouve_but (c::e1, e2) but 
                     
                                     
(* Enchaine generation d'equation et unification *)                                   
let inference (t_orig : pterm) : string =
  let t = alpha_conversion t_orig in
  let fv = free_vars t in 
  compteur_var := 0; 
  let e0 = List.map (fun v -> (v, VarT (nouvelle_var ()))) fv in
  let e : equa_zip = ([], genere_equa t (VarT "but") e0) in
  try 
    (let res = unification e "but" in
     (print_term t_orig)^" -> typable avec le type "^(print_type res))
  with Echec_unif bla -> (print_term t_orig)^" -> pas typable : "^bla
                                 
