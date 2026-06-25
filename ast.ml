(* ast.ml *)
type expr =
  | Number of int
  | Float of float
  | Identifier of string
  | BinaryOp of expr * binary_op * expr
  | UnaryOp of unary_op * expr
  | TupleExpr of expr * expr
  | IfThenElse of expr * expr * expr
  | While of expr * expr
  | For of string * expr * expr * expr
  | Assignment of string * expr
  | TypeDecl of string * data_type * expr
  | Print of expr option
  | Input of string
  | Sequence of expr * expr
  | First of expr
  | Second of expr
  | VectorIndexed of expr * expr  (* vector and index expression *)
  | MatrixIndexed of expr * expr * expr  (* matrix, row index, column index expressions *)
  | VectorIndexAssignment of expr * expr * expr  (* vector, index, and value expressions *)
  | MatrixIndexAssignment of expr * expr * expr * expr  (* matrix, row index, column index, and value *)
  | Boolean of bool
  | Vector of expr list
  | Matrix of expr list list
  | Parenthesized of expr
  | Block of expr
  | UninitVector of expr 
  | UninitMatrix of expr * expr
  
and binary_op =
  | PlusN | MinusN | TimesN | DivN | RemN      (* Numeric operators *)
  | AddV | DotMulV | CrossMulV       (* Vector operators *)
  | AddM | MulM                      (* Matrix operators *)
  | Equals | Gt | Lt | And | Or      (* Comparison/logical operators *)

and unary_op =
  | Transpose    (* Matrix/vector transpose *)
  | Dimension    (* Dimension of vector/matrix *)
  | Magnitude    (* Vector/matrix magnitude/determinant *)

and data_type =
  | MatrixType
  | VectorType
  | FloatType
  | IntType
  | BooleanType