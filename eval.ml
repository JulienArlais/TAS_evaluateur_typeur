open Main
open Ast

let test_input_term (t : pterm) =

  (* Terme original (Print) *)
  print_endline " 1. Terme original :";
  print_endline (print_term t);

  (* Alpha-conversion *)
  let t_alpha = alpha_conversion t in
  print_endline "\n 2. Terme après alpha-conversion :";
  print_endline (print_term t_alpha);
  
  (* Évaluation *)
  (try 
    let t_eval = etape_eval t in
    print_endline "\n 3. Terme après une étape d'évaluation :";
    print_endline (print_term t_eval)
  with Failure msg -> print_endline ("\n3. Évaluation échouée ou incomplète : " ^ msg));
  
  (* Génération d'équations *)
  compteur_var := 0;
  let t_type = VarT "Tgoal" in
  print_endline "\n 4. Génération d'équations de typage :";
  (try
    let fv = free_vars t_alpha in 
    let e_init = List.map (fun v -> (v, VarT (nouvelle_var ()))) fv in
    print_endline ("Environnement initial : " ^ (print_env e_init));
    let equations = genere_equa t_alpha t_type e_init in
    print_endline "Équations générées :";
    print_equations equations;
    
    (* Unification *)
    print_endline "\n 5. Unification) :";
    (try
      let result_type = unification ([], equations) "Tgoal" in
      print_endline ("Type résolu par unification : " ^ (print_type result_type));
    with Echec_unif msg -> print_endline ("Échec de l'unification : " ^ msg));
    
  with Echec_unif msg -> print_endline ("Génération d'équations échouée : " ^ msg)
  | Failure msg -> print_endline ("Génération d'équations échouée : " ^ msg));

  (* Inférence *)
  print_endline "\n 6. Inférence :";
  (try
    let final_type_str = inference t in 
    print_endline ("Type final par inference : " ^ final_type_str);
  with Echec_unif msg -> print_endline ("Inférence échouée : " ^ msg)
  | Failure msg -> print_endline ("Inférence échouée : " ^ msg));

  print_endline "\n---------------------------------------------------\n";
  ()


let () =
  try
    let lexbuf = 
      if Array.length Sys.argv > 1 then
        let filename = Sys.argv.(1) in
        let ic = open_in filename in
        Lexing.from_channel ic
      else
        Lexing.from_channel stdin
    in
    let t = Parser.pterm Lexer.token lexbuf in
    test_input_term t;
    
  with
  | Parsing.Parse_error -> 
    print_endline "Erreur de syntaxe"
  | Sys_error msg ->
    print_endline ("Erreur: " ^ msg)
  | Failure msg ->
    print_endline ("Erreur: " ^ msg)
  | Echec_unif msg ->
    print_endline ("Erreur d'unification : " ^ msg)
