{
  open Parser
}
rule token = parse
  | [' ' '\t' '\r' '\n']+    { token lexbuf }
  | '['              { LBRA }
  | ']'              { RBRA }
  | '('              { LPAR }
  | ')'              { RPAR }  
  | ','              { VIR }
  | '+'              { PLUS }
  | '-'              { MOINS }
  | "="              { EQ }
  | "->"             { FLECH }
  | "::"             { CONS }
  | "fun"            { FUN }
  | "Nat"            { NAT }
  | "let"            { LET }
  | "in"             { IN }
  | "ifZ"            { IFZ }
  | "ifE"            { IFE }
  | "then"           { THEN }
  | "else"           { ELSE }
  | "head"           { HEAD }
  | "tail"           { TAIL }
  | "ptfix"          { PTFIX }
  | ('-')?['0'-'9']+ as lxm { INT (int_of_string lxm) }
  | ['a'-'z''A'-'Z''_']['a'-'z''A'-'Z''0'-'9''_']* as lxm { IDENT(lxm) }
  | eof              { EOF }
  | _                { failwith "Unexpected character in lexer" }

