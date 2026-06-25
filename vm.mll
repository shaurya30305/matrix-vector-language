{
  open Parser
  
  let token_to_string = function
    | NUMBER n -> "NUMBER(" ^ string_of_int n ^ ")"
    | FLOAT f -> "FLOAT(" ^ string_of_float f ^ ")"
    | LBRACKET -> "LBRACKET"
    | RBRACKET -> "RBRACKET"
    | LSQUARE -> "LSQUARE"
    | RSQUARE -> "RSQUARE"
    | COMMA -> "COMMA"
    | PLUSN -> "PLUSN"
    | MINUSN -> "MINUSN"
    | TIMESN -> "TIMESN"
    | DIVN -> "DIVN"
    | REMN -> "REMN"
    | EXPN -> "EXPN"
    | ADDV -> "ADDV"
    | DOTMULV -> "DOTMULV"
    | CROSSMULV -> "CROSSMULV"
    | ADDM -> "ADDM"
    | MULM -> "MULM"
    | STR s -> "STR(" ^ s ^ ")"
    | ASSIGN -> "ASSIGN"
    | IF -> "IF"
    | THEN -> "THEN"
    | ELSE -> "ELSE"
    | WHILE -> "WHILE"
    | INPUT -> "INPUT"
    | PRINT -> "PRINT"
    | EOF -> "EOF"
    | EQUALS -> "EQUALS"
    | GT -> "GT"
    | LT -> "LT"
    | AND -> "AND"
    | OR -> "OR"
    | TYPE -> "TYPE"
    | TUPLE -> "TUPLE"
    | FST -> "FST"
    | SND -> "SND"
    | CMT -> "CMT"
    | FOR -> "FOR"
    | T -> "T"
    | INIT -> "INIT"
    | F -> "F"
    | SEP -> "SEP"
    | OPEN -> "OPEN"
    | CLOSE -> "CLOSE"
    | TRANSPOSE -> "TRANSPOSE"
    | DIMENSION -> "DIMENSION"
    | OPENMAG -> "OPENMAG"
    | CLOSEMAG -> "CLOSEMAG"
    | MAT -> "MAT"
    | UNKNOWN c -> "UNKNOWN('" ^ String.make 1 c ^ "')"
}
 
let digit = ['0'-'9']
let integer = digit+
let float = digit+ '.' digit+
let space = [' ' '\t' '\n' '\r']
let whitespace = [' ' '\t']
let letter = ['a'-'z' 'A'-'Z']
let word = letter (letter | digit | '_' | '\'')*

rule token = parse  
  | space     { token lexbuf }
  | '#'       { comment lexbuf }
  | float as f { FLOAT(float_of_string f) }
  | integer as num { NUMBER(int_of_string num) }
  (* Multi-character operators need to come before single-character ones *)
  | "+v"      { ADDV }
  | "mat"     { MAT }
  | "+m"      { ADDM }
  | "*m"      { MULM }
  | "^T"      { TRANSPOSE }
  | "^D"      { DIMENSION }
  | "_||"     { OPENMAG }
  | "||_"     { CLOSEMAG }
  | ":="      { ASSIGN }
  | "=="      { EQUALS }
  | whitespace 'v' whitespace  { OR }
  (* Reserved keywords *)
  | "IF"      { IF }
  | "THEN"    { THEN }
  | "ELSE"    { ELSE }
  | "WHILE"   { WHILE }
  | "INPUT"   { INPUT }
  | "PRINT"   { PRINT }
  | "FOR"     { FOR }
  | "type"    { TYPE }
  | "int"     { STR "int" }  (* Ensure this is recognized correctly *)
  | "float"   { STR "float" }
  | "vector"  { STR "vector" }
  | "matrix"  { STR "matrix" }
  | "boolean" { STR "boolean" }
  | "true"    { T }
  | "false"   { F }
  | "{1}"     { FST }
  | "{2}"     { SND }
  (* Single-character operators *)
  | '{'       { OPEN }
  | '}'       { CLOSE }
  | '('       { LBRACKET }
  | ')'       { RBRACKET }
  | '['       { LSQUARE }
  | ']'       { RSQUARE }
  | ','       { COMMA }
  | '+'       { PLUSN }
  | '-'       { MINUSN } 
  | '/'       { DIVN }
  | '%'       { REMN }
  | '*'       { TIMESN }
  | '.'       { DOTMULV }
  | 'x'       { CROSSMULV }
  | '>'       { GT }
  | '<'       { LT }
  | '^'       { AND }
  | '|'       { TUPLE }
  | ";"       { SEP }
  | "init" { INIT }
  (* Identifier *)
  | word as str { STR str }
  | eof       { EOF }
  | _ as c    { UNKNOWN c } (* Return unknown characters instead of failing *)

and comment = parse
  | '\n'      { token lexbuf }
  | eof       { EOF }
  | _         { comment lexbuf }

