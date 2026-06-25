open Ast
open Vm 
open Typecheck
open Interpreter 

let rec string_of_binary_op = function
  | PlusN -> "+"
  | MinusN -> "-"
  | TimesN -> "*"
  | DivN -> "/"
  | RemN -> "%"
  | AddV -> "+v"
  | DotMulV -> "."
  | CrossMulV -> "x"
  | AddM -> "+m"
  | MulM -> "*m"
  | Equals -> "=="
  | Gt -> ">"
  | Lt -> "<"
  | And -> "^"
  | Or -> "v"

let rec string_of_unary_op = function
  | Transpose -> "^T"
  | Dimension -> "^D"
  | Magnitude -> "||.||"

let rec string_of_data_type = function
  | MatrixType -> "matrix"
  | VectorType -> "vector"
  | FloatType -> "float"
  | IntType -> "int"
  | BooleanType -> "boolean"

let rec string_of_expr = function
 | Number n -> string_of_int n
 | Float f -> string_of_float f
 | Identifier id -> id
 | BinaryOp(e1, op, e2) -> 
     "(" ^ string_of_expr e1 ^ " " ^ string_of_binary_op op ^ " " ^ string_of_expr e2 ^ ")"
 | UnaryOp(op, e) -> 
     (match op with
     | Transpose | Dimension -> string_of_expr e ^ string_of_unary_op op
     | Magnitude -> "*||" ^ string_of_expr e ^ "||*")
 | TupleExpr(e1, e2) -> 
     "|" ^ string_of_expr e1 ^ ", " ^ string_of_expr e2 ^ "|"
 | IfThenElse(cond, then_expr, else_expr) ->
     "IF " ^ string_of_expr cond ^ " THEN " ^ string_of_expr then_expr ^ 
     " ELSE " ^ string_of_expr else_expr
 | While(cond, body) ->
     "WHILE " ^ string_of_expr cond ^ " " ^ string_of_expr body
 | For(var, init, limit, body) ->
     "FOR(" ^ var ^ ", " ^ string_of_expr init ^ ", " ^ 
     string_of_expr limit ^ ") " ^ string_of_expr body
 | Assignment(var, e) ->
     var ^ " := " ^ string_of_expr e
 | TypeDecl(var, typ, e) ->
     "type " ^ string_of_data_type typ ^ " " ^ var ^ " := " ^ string_of_expr e
 | Print(None) -> "PRINT()"
 | Print(Some e) -> "PRINT(" ^ string_of_expr e ^ ")"
 | Input(filename) -> "INPUT(" ^ filename ^ ")"
 | Sequence(e1, e2) -> 
     string_of_expr e1 ^ ";\n" ^ string_of_expr e2
 | First(e) -> "{1}" ^ string_of_expr e
 | Second(e) -> "{2}" ^ string_of_expr e
 | Boolean(true) -> "true"
 | Boolean(false) -> "false"
 | Vector(elems) -> 
     "[" ^ String.concat ", " (List.map string_of_expr elems) ^ "]"
 | Matrix(rows) -> 
     "mat[" ^ String.concat ", " 
       (List.map (fun row -> "[" ^ String.concat ", " (List.map string_of_expr row) ^ "]") rows) ^ "]"
 | Parenthesized(e) -> "(" ^ string_of_expr e ^ ")"
 | Block(e) -> "{\n" ^ string_of_expr e ^ "\n}"
 | VectorIndexed(vector, index) ->
     string_of_expr vector ^ "[" ^ string_of_expr index ^ "]"
 | MatrixIndexed(matrix, row, col) ->
     string_of_expr matrix ^ "[" ^ string_of_expr row ^ "][" ^ string_of_expr col ^ "]"
 | VectorIndexAssignment(vector, index, value) ->
     string_of_expr (VectorIndexed(vector, index)) ^ " := " ^ string_of_expr value
 | MatrixIndexAssignment(matrix, row, col, value) ->
     string_of_expr (MatrixIndexed(matrix, row, col)) ^ " := " ^ string_of_expr value
 | UninitVector(size) ->
    "(" ^ string_of_expr size ^ ")"
| UninitMatrix(rows, cols) ->
    "(" ^ string_of_expr rows ^ ", " ^ string_of_expr cols ^ ")"    
let rec debug_print_expr indent expr =
 let ind = String.make indent ' ' in
 match expr with
 | Number n -> Printf.printf "%sNumber(%d)\n" ind n
 | Float f -> Printf.printf "%sFloat(%f)\n" ind f
 | Identifier id -> Printf.printf "%sIdentifier(\"%s\")\n" ind id
 | BinaryOp(e1, op, e2) -> 
     Printf.printf "%sBinaryOp(\n" ind;
     debug_print_expr (indent+2) e1;
     Printf.printf "%s  op=%s\n" ind (string_of_binary_op op);
     debug_print_expr (indent+2) e2;
     Printf.printf "%s)\n" ind
 | UnaryOp(op, e) ->
     Printf.printf "%sUnaryOp(%s,\n" ind (string_of_unary_op op);
     debug_print_expr (indent+2) e;
     Printf.printf "%s)\n" ind
 | TupleExpr(e1, e2) ->
     Printf.printf "%sTupleExpr(\n" ind;
     debug_print_expr (indent+2) e1;
     debug_print_expr (indent+2) e2;
     Printf.printf "%s)\n" ind
 | IfThenElse(cond, then_expr, else_expr) ->
     Printf.printf "%sIfThenElse(\n" ind;
     Printf.printf "%s  condition=\n" ind;
     debug_print_expr (indent+4) cond;
     Printf.printf "%s  then=\n" ind;
     debug_print_expr (indent+4) then_expr;
     Printf.printf "%s  else=\n" ind;
     debug_print_expr (indent+4) else_expr;
     Printf.printf "%s)\n" ind
 | While(cond, body) ->
     Printf.printf "%sWhile(\n" ind;
     Printf.printf "%s  condition=\n" ind;
     debug_print_expr (indent+4) cond;
     Printf.printf "%s  body=\n" ind;
     debug_print_expr (indent+4) body;
     Printf.printf "%s)\n" ind
 | For(var, init, limit, body) ->
     Printf.printf "%sFor(\n" ind;
     Printf.printf "%s  var=\"%s\"\n" ind var;
     Printf.printf "%s  init=\n" ind;
     debug_print_expr (indent+4) init;
     Printf.printf "%s  limit=\n" ind;
     debug_print_expr (indent+4) limit;
     Printf.printf "%s  body=\n" ind;
     debug_print_expr (indent+4) body;
     Printf.printf "%s)\n" ind
 | Assignment(var, e) ->
     Printf.printf "%sAssignment(\n" ind;
     Printf.printf "%s  var=\"%s\"\n" ind var;
     Printf.printf "%s  value=\n" ind;
     debug_print_expr (indent+4) e;
     Printf.printf "%s)\n" ind
 | TypeDecl(var, typ, e) ->
     Printf.printf "%sTypeDecl(\n" ind;
     Printf.printf "%s  var=\"%s\"\n" ind var;
     Printf.printf "%s  type=%s\n" ind (string_of_data_type typ);
     Printf.printf "%s  value=\n" ind;
     debug_print_expr (indent+4) e;
     Printf.printf "%s)\n" ind
 | Print(None) ->
     Printf.printf "%sPrint(None)\n" ind
 | Print(Some e) ->
     Printf.printf "%sPrint(\n" ind;
     debug_print_expr (indent+2) e;
     Printf.printf "%s)\n" ind
 | Input(filename) ->
     Printf.printf "%sInput(\"%s\")\n" ind filename
 | Sequence(e1, e2) ->
     Printf.printf "%sSequence(\n" ind;
     debug_print_expr (indent+2) e1;
     debug_print_expr (indent+2) e2;
     Printf.printf "%s)\n" ind
 | First(e) ->
     Printf.printf "%sFirst(\n" ind;
     debug_print_expr (indent+2) e;
     Printf.printf "%s)\n" ind
 | Second(e) ->
     Printf.printf "%sSecond(\n" ind;
     debug_print_expr (indent+2) e;
     Printf.printf "%s)\n" ind
 | Boolean(b) ->
     Printf.printf "%sBoolean(%b)\n" ind b
 | Vector(elems) ->
     Printf.printf "%sVector[\n" ind;
     List.iter (debug_print_expr (indent+2)) elems;
     Printf.printf "%s]\n" ind
 | Matrix(rows) ->
     Printf.printf "%sMatrix[\n" ind;
     List.iter (fun row ->
         Printf.printf "%s  row[\n" ind;
         List.iter (debug_print_expr (indent+4)) row;
         Printf.printf "%s  ]\n" ind
       ) rows;
     Printf.printf "%s]\n" ind
 | Parenthesized(e) ->
     Printf.printf "%sParenthesized(\n" ind;
     debug_print_expr (indent+2) e;
     Printf.printf "%s)\n" ind
 | Block(e) ->
     Printf.printf "%sBlock(\n" ind;
     debug_print_expr (indent+2) e;
     Printf.printf "%s)\n" ind
 | VectorIndexed(vector, index) ->
     Printf.printf "%sVectorIndexed(\n" ind;
     Printf.printf "%s  vector=\n" ind;
     debug_print_expr (indent+4) vector;
     Printf.printf "%s  index=\n" ind;
     debug_print_expr (indent+4) index;
     Printf.printf "%s)\n" ind
 | MatrixIndexed(matrix, row, col) ->
     Printf.printf "%sMatrixIndexed(\n" ind;
     Printf.printf "%s  matrix=\n" ind;
     debug_print_expr (indent+4) matrix;
     Printf.printf "%s  row=\n" ind;
     debug_print_expr (indent+4) row;
     Printf.printf "%s  col=\n" ind;
     debug_print_expr (indent+4) col;
     Printf.printf "%s)\n" ind
 | VectorIndexAssignment(vector, index, value) ->
     Printf.printf "%sVectorIndexAssignment(\n" ind;
     Printf.printf "%s  vector=\n" ind;
     debug_print_expr (indent+4) vector;
     Printf.printf "%s  index=\n" ind;
     debug_print_expr (indent+4) index;
     Printf.printf "%s  value=\n" ind;
     debug_print_expr (indent+4) value;
     Printf.printf "%s)\n" ind
 | MatrixIndexAssignment(matrix, row, col, value) ->
     Printf.printf "%sMatrixIndexAssignment(\n" ind;
     Printf.printf "%s  matrix=\n" ind;
     debug_print_expr (indent+4) matrix;
     Printf.printf "%s  row=\n" ind;
     debug_print_expr (indent+4) row;
     Printf.printf "%s  col=\n" ind;
     debug_print_expr (indent+4) col;
     Printf.printf "%s  value=\n" ind;
     debug_print_expr (indent+4) value;
     Printf.printf "%s)\n" ind
 | UninitVector(size) ->
    Printf.printf "%sUninitVector(\n" ind;
    debug_print_expr (indent+2) size;
    Printf.printf "%s)\n" ind
| UninitMatrix(rows, cols) ->
    Printf.printf "%sUninitMatrix(\n" ind;
    Printf.printf "%s  rows=\n" ind;
    debug_print_expr (indent+4) rows;
    Printf.printf "%s  cols=\n" ind;
    debug_print_expr (indent+4) cols;
    Printf.printf "%s)\n" ind    
let main () =
  
let input_channel = 
  if Array.length Sys.argv > 1 then begin
    let filename = Sys.argv.(1) in
    Printf.printf "Reading from file: %s\n" filename;
    open_in filename
  end else begin
    Printf.printf "Reading from standard input...\n";
    stdin
  end
  in
  
  Printf.printf "Starting parser...\n";
  let lexbuf = Lexing.from_channel input_channel in
  Printf.printf "Created lexbuf, starting parsing...\n";
  try
    let result = Parser.program Vm.token lexbuf in
    print_endline "Parsing successful!";
    
    (* Close the input file if we opened one *)
    if input_channel <> stdin then
      close_in input_channel;
    
    Printf.printf "Starting type checking...\n";
    let _ = Typecheck.type_of Typecheck.empty_env result in
    print_endline "Type checking successful!";
    
    print_endline "\nOriginal input representation:";
    print_endline (string_of_expr result);
    print_endline "\nAST Structure:";
    debug_print_expr 0 result;
    
    (* Add interpreter execution here *)
    print_endline "\n--- Executing Program ---";
    
    (* Create empty initial environment *)
    let empty_env = [] in
    
    (* Execute the program using envbuild *)
    Printf.printf "Starting interpretation...\n";
    let final_env = envbuild empty_env result in
    print_endline "Interpretation complete!";
    
    (* Print the final environment *)
    print_endline "\n--- Final Environment ---";
    print_environment final_env;
    
    flush stdout
  with
  | Typecheck.Wrong expr -> 
      Printf.eprintf "Type error in expression: %s\n" (string_of_expr expr);
      if input_channel <> stdin then close_in input_channel
  | Parsing.Parse_error -> 
      Printf.eprintf "Syntax error encountered!\n";
      let pos = Lexing.lexeme_start_p lexbuf in
      Printf.eprintf "Syntax error at line %d, position %d\n" 
        pos.pos_lnum (pos.pos_cnum - pos.pos_bol);
      Printf.eprintf "Current token: %s\n" (Lexing.lexeme lexbuf);
      if input_channel <> stdin then close_in input_channel
  | RuntimeError msg ->
      Printf.eprintf "Runtime error: %s\n" msg;
      if input_channel <> stdin then close_in input_channel
  | e -> 
      Printf.eprintf "Error: %s\n" (Printexc.to_string e);
      if input_channel <> stdin then close_in input_channel

let () = main ()