/* Type definitions that will be visible in the interface */
%{
  open Ast
  (* Debug print function *)
  let debug msg =
    Printf.eprintf "[DEBUG] %s\n" msg;
    flush stderr
%}

%token <int> NUMBER
%token <float> FLOAT
%token <string> STR
%token <char> UNKNOWN
%token LBRACKET RBRACKET LSQUARE RSQUARE COMMA
%token PLUSN MINUSN TIMESN DIVN REMN EXPN 
%token ADDV DOTMULV CROSSMULV ADDM MULM
%token ASSIGN IF THEN ELSE WHILE INPUT PRINT EOF FOR
%token EQUALS GT LT AND OR
%token TYPE TUPLE FST SND CMT
%token T F SEP OPEN CLOSE
%token INIT
%token TRANSPOSE DIMENSION OPENMAG CLOSEMAG
%token MAT  /* New token for matrix prefix */

%type <Ast.expr> program
%type <Ast.expr> expr
%type <Ast.expr> expr_list
%type <Ast.expr> simple_expr
%type <Ast.expr> block
%type <Ast.expr> vector
%type <Ast.expr> matrix
%type <Ast.expr list> expr_comma_list
%type <Ast.expr list> nonempty_expr_comma_list
%type <Ast.expr list list> vector_comma_list
%type <Ast.data_type> type_name
%left SEP                                
%right ASSIGN
%left OR
%left AND
%left EQUALS
%left GT LT
%left PLUSN MINUSN ADDV ADDM                      
%left TIMESN DIVN REMN DOTMULV CROSSMULV MULM
%right EXPN                                
%nonassoc TRANSPOSE DIMENSION              
%left TUPLE                                
%nonassoc FST SND                          
%nonassoc OPENMAG CLOSEMAG                 
%nonassoc IF THEN ELSE WHILE FOR
%start program
%%
program:
    expr_list EOF { debug "Parsed program successfully"; $1 }
  ;
expr_list:
    expr { debug "expr_list: single expr"; $1 }
  | expr SEP { debug "expr_list: expr with trailing semicolon"; $1 }
  | expr SEP expr_list { debug "expr_list: expr followed by more exprs"; Sequence($1, $3) }
  ;
expr:
    simple_expr { debug "expr: simple_expr"; $1 }
  | expr PLUSN expr { debug "expr: binary plus"; BinaryOp($1, PlusN, $3) }
  | expr MINUSN expr { debug "expr: binary minus"; BinaryOp($1, MinusN, $3) }
  | expr TIMESN expr { debug "expr: binary times"; BinaryOp($1, TimesN, $3) }
  | expr DIVN expr { debug "expr: binary divide"; BinaryOp($1, DivN, $3) }
  | expr REMN expr { debug "expr: binary remainder"; BinaryOp($1, RemN, $3) }
  | expr ADDV expr { debug "expr: vector addition"; BinaryOp($1, AddV, $3) }
  | expr DOTMULV expr { debug "expr: dot product"; BinaryOp($1, DotMulV, $3) }
  | expr CROSSMULV expr { debug "expr: cross product"; BinaryOp($1, CrossMulV, $3) }
  | expr ADDM expr { debug "expr: matrix addition"; BinaryOp($1, AddM, $3) }
  | expr MULM expr { debug "expr: matrix multiplication"; BinaryOp($1, MulM, $3) }
  | expr EQUALS expr { debug "expr: equals comparison"; BinaryOp($1, Equals, $3) }
  | expr GT expr { debug "expr: greater than"; BinaryOp($1, Gt, $3) }
  | expr LT expr { debug "expr: less than"; BinaryOp($1, Lt, $3) }
  | expr AND expr { debug "expr: logical and"; BinaryOp($1, And, $3) }
  | expr OR expr { debug "expr: logical or"; BinaryOp($1, Or, $3) }
  | expr TRANSPOSE { debug "expr: transpose"; UnaryOp(Transpose, $1) }
  | expr DIMENSION { debug "expr: dimension"; UnaryOp(Dimension, $1) }
  | STR ASSIGN expr { debug "expr: assignment"; Assignment($1, $3) }
  | simple_expr LSQUARE expr RSQUARE ASSIGN expr { 
      debug "expr: vector index assignment"; 
      VectorIndexAssignment($1, $3, $6) 
    }
  | simple_expr LSQUARE expr RSQUARE LSQUARE expr RSQUARE ASSIGN expr { 
      debug "expr: matrix index assignment"; 
      MatrixIndexAssignment($1, $3, $6, $9) 
    }
  | TYPE type_name STR ASSIGN expr { debug "expr: type declaration"; TypeDecl($3, $2, $5) }
  | IF expr THEN block ELSE block { debug "expr: if-then-else"; IfThenElse($2, $4, $6) }
  | WHILE expr block { debug "expr: while loop"; While($2, $3) }
  | FOR LBRACKET STR COMMA expr COMMA expr RBRACKET block { debug "expr: for loop"; For($3, $5, $7, $9) }
  ;

simple_expr:
    NUMBER { debug ("simple_expr: number " ^ string_of_int $1); Number($1) }
  | FLOAT { debug ("simple_expr: float " ^ string_of_float $1); Float($1) }
  | STR { debug ("simple_expr: identifier " ^ $1); Identifier($1) }
  | INIT LBRACKET expr RBRACKET { debug "simple_expr: init vector"; UninitVector($3) }
  | INIT LBRACKET expr COMMA expr RBRACKET { debug "simple_expr: init matrix"; UninitMatrix($3, $5) }
  | LBRACKET expr RBRACKET { debug "simple_expr: parenthesized expr"; Parenthesized($2) }
  | OPEN expr_list CLOSE { debug "simple_expr: block"; Block($2) }
  | OPENMAG expr CLOSEMAG { debug "simple_expr: magnitude"; UnaryOp(Magnitude, $2) }
  | TUPLE expr COMMA expr TUPLE { debug "simple_expr: tuple"; TupleExpr($2, $4) }
  | FST expr { debug "simple_expr: first"; First($2) }
  | SND expr { debug "simple_expr: second"; Second($2) }
  | PRINT LBRACKET RBRACKET { debug "simple_expr: print()"; Print(None) }
  | PRINT LBRACKET expr RBRACKET { debug "simple_expr: print with expr"; Print(Some($3)) }
  | INPUT LBRACKET STR RBRACKET { debug "simple_expr: input"; Input($3) }
  | T { debug "simple_expr: true"; Boolean(true) }
  | F { debug "simple_expr: false"; Boolean(false) }
  | vector { debug "simple_expr: vector"; $1 }
  | matrix { debug "simple_expr: matrix"; $1 }
  | simple_expr LSQUARE expr RSQUARE { 
      debug "simple_expr: vector indexing"; 
      VectorIndexed($1, $3) 
    }
  | simple_expr LSQUARE expr RSQUARE LSQUARE expr RSQUARE { 
      debug "simple_expr: matrix indexing"; 
      MatrixIndexed($1, $3, $6) 
    }

;

block:
    OPEN expr_list CLOSE { debug "block: with expressions"; Block($2) }
  ;


vector:
    LSQUARE expr_comma_list RSQUARE { 
      debug "vector: creating vector from list"; 
      let result = Vector($2) in
      debug ("vector: created with " ^ string_of_int (List.length $2) ^ " elements");
      result
    }
  ;

matrix:
    MAT LSQUARE vector_comma_list RSQUARE { 
      debug "matrix: creating matrix"; 
      let result = Matrix($3) in
      debug ("matrix: created with " ^ string_of_int (List.length $3) ^ " rows");
      result
    }
  ;

expr_comma_list:
    /* empty */ { debug "expr_comma_list: empty"; [] }
  | nonempty_expr_comma_list { debug "expr_comma_list: nonempty"; $1 }
  ;

nonempty_expr_comma_list:
    expr { debug "nonempty_expr_comma_list: single expr"; [$1] }
  | expr COMMA nonempty_expr_comma_list { 
      debug "nonempty_expr_comma_list: expr and more"; 
      let result = $1 :: $3 in
      debug ("nonempty_expr_comma_list: list with " ^ string_of_int (List.length result) ^ " elements");
      result
    }
  ;


vector_comma_list:
    vector { 
      debug "vector_comma_list: single vector"; 
      match $1 with 
      | Vector v -> 
          debug "vector_comma_list: extracted vector elements";
          [v]
      | _ -> 
          debug "vector_comma_list: ERROR - expected vector";
          failwith "Expected vector" 
    }
  | vector COMMA vector_comma_list { 
      debug "vector_comma_list: vector and more";
      let row = match $1 with
                | Vector v -> 
                    debug "vector_comma_list: extracted vector elements";
                    v
                | _ -> 
                    debug "vector_comma_list: ERROR - expected vector";
                    failwith "Expected vector" 
      in
      let result = row :: $3 in
      debug ("vector_comma_list: list with " ^ string_of_int (List.length result) ^ " rows");
      result
    }
  ;

type_name:
    STR { 
      debug ("type_name: matching " ^ $1);
      match $1 with
      | "matrix" -> debug "type_name: matched matrix"; MatrixType
      | "vector" -> debug "type_name: matched vector"; VectorType
      | "float" -> debug "type_name: matched float"; FloatType
      | "int" -> debug "type_name: matched int"; IntType
      | "boolean" -> debug "type_name: matched boolean"; BooleanType
      | _ -> debug ("type_name: unknown type " ^ $1); failwith ("Unknown type: " ^ $1)
    }
  ;