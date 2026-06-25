open Ast

type types = 
  | Bool
  | Int
  | Float
  | Vector of int
  | Matrix of int * int
  | Tuple of types * types
  | Unit

exception Wrong of expr

let debug_enabled = true

let debug msg =
  if debug_enabled then
    Printf.eprintf "[TYPECHECKER DEBUG] %s\n%!" msg

let rec string_of_type = function
  | Bool -> "Bool"
  | Int -> "Int"
  | Float -> "Float"
  | Vector n -> Printf.sprintf "Vector(%d)" n
  | Matrix(m, n) -> Printf.sprintf "Matrix(%d,%d)" m n
  | Tuple(t1, t2) -> Printf.sprintf "Tuple(%s,%s)" (string_of_type t1) (string_of_type t2)
  | Unit -> "Unit"

let string_of_data_type = function
  | IntType -> "IntType"
  | FloatType -> "FloatType"
  | BooleanType -> "BooleanType"
  | VectorType -> "VectorType"
  | MatrixType -> "MatrixType"

let rec string_of_env env =
  String.concat ", " (List.map (fun (name, typ) -> name ^ ":" ^ string_of_type typ) env)

type type_env = (string * types) list

let empty_env : type_env = []

let lookup env name =
  debug (Printf.sprintf "Looking up '%s' in environment: %s" name (string_of_env env));
  try 
    let result = List.assoc name env in
    debug (Printf.sprintf "Found '%s' with type %s" name (string_of_type result));
    Some result
  with Not_found -> 
    debug (Printf.sprintf "Did NOT find '%s' in environment" name);
    None

let extend env name typ =
  debug (Printf.sprintf "Extending environment with %s : %s" name (string_of_type typ));
  (name, typ) :: env

let convert_data_type = function
  | IntType -> Int
  | FloatType -> Float
  | BooleanType -> Bool
  | VectorType -> Vector(-1)
  | MatrixType -> Matrix(-1, -1)

let vector_dim elements =
  List.length elements

let matrix_dims rows =
  match rows with
  | [] -> (0, 0)
  | first_row :: _ ->
      let num_rows = List.length rows in
      let num_cols = List.length first_row in
      if List.exists (fun row -> List.length row <> num_cols) rows then
        raise (Failure "Inconsistent matrix dimensions")
      else
        (num_rows, num_cols)

let rec compatible_types t1 t2 =
  debug (Printf.sprintf "Checking compatibility between %s and %s" (string_of_type t1) (string_of_type t2));
  let result = match (t1, t2) with
  | (Int, Int) | (Float, Float) | (Bool, Bool) | (Unit,Unit) -> true
  | (Vector n1, Vector n2) -> n1 = n2 || n1 = -1 || n2 = -1
  | (Matrix(m1, n1), Matrix(m2, n2)) -> 
      (m1 = m2 || m1 = -1 || m2 = -1) && (n1 = n2 || n1 = -1 || n2 = -1)
  | (Tuple(a1, b1), Tuple(a2, b2)) -> 
      compatible_types a1 a2 && compatible_types b1 b2
  | _ -> false
  in
  debug (Printf.sprintf "Types %s compatible with %s: %B" 
         (string_of_type t1) (string_of_type t2) result);
  result

let rec collect_declarations env expr =
  debug (Printf.sprintf "Collecting declarations for expr in env: %s" (string_of_env env));
  match expr with
  | TypeDecl(name, typ, value) ->
      debug (Printf.sprintf "Found type declaration for '%s' of type %s" 
             name (string_of_data_type typ));
      let expected_type = convert_data_type typ in
      
      let actual_type = type_of env value in
      
      let refined_type = 
        match (expected_type, actual_type) with
        | (Vector(-1), Vector n) -> Vector n
        | (Matrix(-1, -1), Matrix(m, n)) -> Matrix(m, n)
        | _ -> expected_type
      in
      
      debug (Printf.sprintf "Adding '%s' with type %s to environment" 
             name (string_of_type refined_type));
      extend env name refined_type
      
  | Assignment(name, value) ->
      (match lookup env name with
       | Some _ -> 
           debug (Printf.sprintf "Variable '%s' already in environment, skipping" name);
           env
       | None -> 
           debug (Printf.sprintf "Inferring type for new variable '%s'" name);
           let inferred_type = type_of env value in
           debug (Printf.sprintf "Inferred type %s for '%s'" 
                  (string_of_type inferred_type) name);
           extend env name inferred_type)
           
  | Sequence(e1, e2) ->
      debug "Processing sequence for declarations";
      let env' = collect_declarations env e1 in
      collect_declarations env' e2
      
  | Block(e) ->
    debug "Processing block for declarations";
    collect_declarations env e
      
  | IfThenElse(_, t, e) ->
    debug "Processing if-then-else for declarations";
    let env' = collect_declarations env t in
    collect_declarations env' e
      
  | While(_, body) ->
      debug "Processing while loop for declarations";
      collect_declarations env body
      
  | For(var, _, _, body) ->
    debug (Printf.sprintf "Processing for loop with variable '%s'" var);
    let loop_env = extend env var Int in
    collect_declarations loop_env body
      
  | _ -> 
      debug "Skipping non-declaration expression";
      env

and type_of (env: type_env) (expr: expr) : types = 
  debug (Printf.sprintf "Type checking expression in environment: %s" (string_of_env env));
  let result = match expr with
  | Number n -> 
      debug (Printf.sprintf "Number %d has type Int" n);
      Int
  | Float f -> 
      debug (Printf.sprintf "Float %f has type Float" f);
      Float
  | Boolean b -> 
      debug (Printf.sprintf "Boolean %B has type Bool" b);
      Bool
  | Identifier id -> 
      debug (Printf.sprintf "Checking identifier '%s'" id);
      (match lookup env id with
       | Some t -> t
       | None -> 
           debug (Printf.sprintf "ERROR: Identifier '%s' not found in environment" id);
           raise (Wrong expr))
  
  | Vector elements ->
      debug "Checking vector literal";
      let n = vector_dim elements in
      debug (Printf.sprintf "Vector has %d elements" n);
      let _ = List.iter (fun e -> 
          let t = type_of env e in
          debug (Printf.sprintf "Vector element has type %s" (string_of_type t));
          if t <> Int && t <> Float then
            (debug (Printf.sprintf "ERROR: Vector element has invalid type %s" (string_of_type t));
             raise (Wrong e))
        ) elements in
      Vector n
  
  | Matrix rows ->
      debug "Checking matrix literal";
      let (m, n) = matrix_dims rows in
      debug (Printf.sprintf "Matrix has dimensions %d x %d" m n);
      let _ = List.iter (fun row ->
          List.iter (fun e ->
              let t = type_of env e in
              debug (Printf.sprintf "Matrix element has type %s" (string_of_type t));
              if t <> Int && t <> Float then
                (debug (Printf.sprintf "ERROR: Matrix element has invalid type %s" (string_of_type t));
                 raise (Wrong e))
            ) row
        ) rows in
      Matrix(m, n)
  
  | BinaryOp(e1, op, e2) ->
      debug (Printf.sprintf "Checking binary operation");
      (match op with
       | PlusN | MinusN | TimesN | DivN | RemN ->
           debug "Numeric operation";
           let t1 = type_of env e1 in
           let t2 = type_of env e2 in
           debug (Printf.sprintf "Operand types: %s and %s" (string_of_type t1) (string_of_type t2));
           if (t1 = Int && t2 = Int) || (t1 = Float && t2 = Float) then
             t1
           else
             (debug "ERROR: Invalid operand types for numeric operation";
              raise (Wrong expr))
       
       | AddV | DotMulV | CrossMulV ->
           debug "Vector operation";
           let t1 = type_of env e1 in
           let t2 = type_of env e2 in
           debug (Printf.sprintf "Operand types: %s and %s" (string_of_type t1) (string_of_type t2));
           (match (t1, t2) with
            | (Vector n1, Vector n2) when n1 = n2 || n1 = -1 || n2 = -1 ->
                if op = DotMulV then Float else Vector (max n1 n2)
            | _ -> 
                debug "ERROR: Invalid operand types for vector operation";
                raise (Wrong expr))
       
       | AddM | MulM ->
           debug "Matrix operation";
           let t1 = type_of env e1 in
           let t2 = type_of env e2 in
           debug (Printf.sprintf "Operand types: %s and %s" (string_of_type t1) (string_of_type t2));
           (match (t1, t2, op) with
            | (Matrix(m1, n1), Matrix(m2, n2), AddM) when m1 = m2 && n1 = n2 ->
                Matrix(m1, n1)
            | (Matrix(m1, n1), Matrix(m2, n2), MulM) when n1 = m2 ->
                Matrix(m1, n2)
            | _ -> 
                debug "ERROR: Invalid operand types for matrix operation";
                raise (Wrong expr))
       
       | Equals | Gt | Lt ->
           debug "Comparison operation";
           let t1 = type_of env e1 in
           let t2 = type_of env e2 in
           debug (Printf.sprintf "Operand types: %s and %s" (string_of_type t1) (string_of_type t2));
           if compatible_types t1 t2 then Bool 
           else (debug "ERROR: Incompatible types in comparison"; raise (Wrong expr))
       
       | And | Or ->
           debug "Logical operation";
           let t1 = type_of env e1 in
           let t2 = type_of env e2 in
           debug (Printf.sprintf "Operand types: %s and %s" (string_of_type t1) (string_of_type t2));
           if t1 = Bool && t2 = Bool then Bool 
           else (debug "ERROR: Non-boolean operands in logical operation"; raise (Wrong expr)))
  
  | UnaryOp(op, e) ->
      debug "Checking unary operation";
      (match op with
       | Transpose ->
           debug "Transpose operation";
           let t = type_of env e in
           debug (Printf.sprintf "Operand type: %s" (string_of_type t));
           (match t with
            | Matrix(m, n) -> Matrix(n, m)
            | _ -> debug "ERROR: Transpose requires matrix"; raise (Wrong expr))
       
       | Dimension ->
           debug "Dimension operation";
           let t = type_of env e in
           debug (Printf.sprintf "Operand type: %s" (string_of_type t));
           (match t with
            | Vector _ | Matrix _ -> Int
            | _ -> debug "ERROR: Dimension requires vector or matrix"; raise (Wrong expr))
       
       | Magnitude ->
           debug "Magnitude operation";
           let t = type_of env e in
           debug (Printf.sprintf "Operand type: %s" (string_of_type t));
           (match t with
            | Vector _ | Matrix _ | Int | Float -> Float
            | _ -> debug "ERROR: Magnitude requires vector, matrix, or number"; raise (Wrong expr)))
  
  | TypeDecl(name, data_type, value) ->
      debug (Printf.sprintf "Checking type declaration for '%s' of type %s" 
             name (string_of_data_type data_type));
      let expected_type = convert_data_type data_type in
      debug (Printf.sprintf "Expected type: %s" (string_of_type expected_type));
      let actual_type = type_of env value in
      debug (Printf.sprintf "Actual type of value: %s" (string_of_type actual_type));
      if compatible_types expected_type actual_type then
        let refined_type = 
          match (expected_type, actual_type) with
          | (Vector(-1), Vector n) -> Vector n
          | (Matrix(-1, -1), Matrix(m, n)) -> Matrix(m, n)
          | _ -> expected_type
        in
        debug (Printf.sprintf "Declaration valid with refined type: %s" 
               (string_of_type refined_type));
        refined_type
      else
        (debug "ERROR: Type declaration value doesn't match expected type";
         raise (Wrong expr))
  
  | Assignment(name, value) ->
      debug (Printf.sprintf "Checking assignment to '%s'" name);
      let value_type = type_of env value in
      debug (Printf.sprintf "Assigned value has type %s" (string_of_type value_type));
      
      (match lookup env name with
       | Some expected_type ->
           debug (Printf.sprintf "Variable '%s' has expected type %s" 
                  name (string_of_type expected_type));
           if compatible_types expected_type value_type then
             expected_type
           else
             (debug "ERROR: Assignment value type doesn't match variable type";
              raise (Wrong expr))
       | None -> 
           debug (Printf.sprintf "ERROR: Assignment to undefined variable '%s'" name);
           raise (Wrong expr))
  
  | IfThenElse(cond, then_expr, else_expr) ->
      debug "Checking if-then-else";
      let cond_type = type_of env cond in
      debug (Printf.sprintf "Condition has type %s" (string_of_type cond_type));
      if cond_type <> Bool then 
        (debug "ERROR: If condition must be boolean"; 
         raise (Wrong expr));
      let then_type = type_of env then_expr in
      debug (Printf.sprintf "Then branch has type %s" (string_of_type then_type));
      let else_type = type_of env else_expr in
      debug (Printf.sprintf "Else branch has type %s" (string_of_type else_type));
      if compatible_types then_type else_type then
        then_type
      else
        (debug "ERROR: Then and else branches have incompatible types";
         raise (Wrong expr))
  
  | While(cond, body) ->
      debug "Checking while loop";
      let cond_type = type_of env cond in
      debug (Printf.sprintf "Condition has type %s" (string_of_type cond_type));
      if cond_type <> Bool then 
        (debug "ERROR: While condition must be boolean";
         raise (Wrong expr));
      let _ = type_of env body in
      debug "While loop is valid";
      Unit
  
  | For(var, start, end_expr, body) ->
      debug (Printf.sprintf "Checking for loop with variable '%s'" var);
      let start_type = type_of env start in
      debug (Printf.sprintf "Start expression has type %s" (string_of_type start_type));
      let end_type = type_of env end_expr in
      debug (Printf.sprintf "End expression has type %s" (string_of_type end_type));
      if start_type <> Int || end_type <> Int then
        (debug "ERROR: For loop bounds must be integers";
         raise (Wrong expr));
      let loop_env = extend env var Int in
      let _ = type_of loop_env body in
      debug "For loop is valid";
      Unit
  
  | Block(e) ->
      debug "Checking block";
      type_of env e
  
  | Sequence(e1, e2) ->
      debug "Checking sequence";
      let _ = type_of env e1 in
      type_of env e2
  
  | Print(None) ->
      debug "Checking print() without arguments";
      Unit
  | Print(Some e) ->
      debug "Checking print() with argument";
      let _ = type_of env e in
      debug "Print statement is valid";
      Unit
  |  Input(prompt) ->
      (debug (Printf.sprintf "Checking input(\"%s\")" prompt);
      match prompt with
      | "int" -> Int
      | "float" -> Float
      | "boolean" -> Bool
      | "vector" -> Vector(-1) (* Default vector with unknown dimension *)
      | "matrix" -> Matrix(-1, -1) (* Default matrix with unknown dimensions *)
      | _ -> 
          debug (Printf.sprintf "WARNING: Unknown input type '%s', defaulting to Float" prompt);
          Float)
  
  | TupleExpr(e1, e2) ->
      debug "Checking tuple expression";
      let t1 = type_of env e1 in
      debug (Printf.sprintf "First element has type %s" (string_of_type t1));
      let t2 = type_of env e2 in
      debug (Printf.sprintf "Second element has type %s" (string_of_type t2));
      Tuple(t1, t2)
  
  | First(e) ->
      debug "Checking first() operation";
      let t = type_of env e in
      debug (Printf.sprintf "Tuple has type %s" (string_of_type t));
      (match t with
       | Tuple(t1, _) -> t1
       | _ -> debug "ERROR: first() requires tuple"; raise (Wrong expr))
  
  | Second(e) ->
      debug "Checking second() operation";
      let t = type_of env e in
      debug (Printf.sprintf "Tuple has type %s" (string_of_type t));
      (match t with
       | Tuple(_, t2) -> t2
       | _ -> debug "ERROR: second() requires tuple"; raise (Wrong expr))
  
  | Parenthesized(e) ->
      debug "Checking parenthesized expression";
      type_of env e
  | VectorIndexed(vector_expr, index_expr) ->
    (debug "Checking vector indexing";
    let vector_type = type_of env vector_expr in
    let index_type = type_of env index_expr in
    debug (Printf.sprintf "Vector has type %s, index has type %s" 
          (string_of_type vector_type) (string_of_type index_type));
    
    (* Check if indexing a vector with an integer *)
    (match (vector_type, index_type) with
     | (Vector _, Int) -> 
         debug "Valid vector indexing";
         Float  (* Vector elements are floats *)
     | (_, Int) -> 
         debug "ERROR: Trying to index a non-vector";
         raise (Wrong expr)
     | (Vector _, _) -> 
         debug "ERROR: Vector index must be an integer";
         raise (Wrong expr)
     | _ -> 
         debug "ERROR: Invalid vector indexing";
         raise (Wrong expr)))

| MatrixIndexed(matrix_expr, row_expr, col_expr) ->
    (debug "Checking matrix indexing";
    let matrix_type = type_of env matrix_expr in
    let row_type = type_of env row_expr in
    let col_type = type_of env col_expr in
    debug (Printf.sprintf "Matrix has type %s, row index has type %s, col index has type %s" 
          (string_of_type matrix_type) (string_of_type row_type) (string_of_type col_type));
    
    (* Check if indexing a matrix with integers *)
    (match (matrix_type, row_type, col_type) with
     | (Matrix(m, n), Int, Int) -> 
         debug "Valid matrix indexing";
         Float  (* Matrix elements are floats *)
     | (_, Int, Int) -> 
         debug "ERROR: Trying to index a non-matrix";
         raise (Wrong expr)
     | (Matrix _, _, _) -> 
         debug "ERROR: Matrix indices must be integers";
         raise (Wrong expr)
     | _ -> 
         debug "ERROR: Invalid matrix indexing";
         raise (Wrong expr)))

| VectorIndexAssignment(vector_expr, index_expr, value_expr) ->
    (debug "Checking vector index assignment";
    let vector_type = type_of env vector_expr in
    let index_type = type_of env index_expr in
    let value_type = type_of env value_expr in
    debug (Printf.sprintf "Vector has type %s, index has type %s, value has type %s" 
          (string_of_type vector_type) (string_of_type index_type) (string_of_type value_type));
    
    (* Check if assigning to a vector with an integer index *)
    (match (vector_type, index_type, value_type) with
     | (Vector n, Int, Float) -> 
         (* Try to check bounds if we know the vector size *)
         (match index_expr with
          | Number idx when n > 0 && idx >= n ->
              debug (Printf.sprintf "ERROR: Index %d out of bounds for vector of size %d" idx n);
              raise (Wrong expr)
          | _ -> 
              debug "Valid vector index assignment";
              vector_type)  (* Return the vector type *)
     | (_, Int, Float) -> 
         debug "ERROR: Trying to index-assign a non-vector";
         raise (Wrong expr)
     | (Vector _, _, Float) -> 
         debug "ERROR: Vector index must be an integer";
         raise (Wrong expr)
     | (Vector _, Int, _) -> 
         debug "ERROR: Vector element must be a float";
         raise (Wrong expr)
     | _ -> 
         debug "ERROR: Invalid vector index assignment";
         raise (Wrong expr)))

| MatrixIndexAssignment(matrix_expr, row_expr, col_expr, value_expr) ->
    (debug "Checking matrix index assignment";
    let matrix_type = type_of env matrix_expr in
    let row_type = type_of env row_expr in
    let col_type = type_of env col_expr in
    let value_type = type_of env value_expr in
    debug (Printf.sprintf "Matrix has type %s, row index has type %s, col index has type %s, value has type %s" 
          (string_of_type matrix_type) (string_of_type row_type) (string_of_type col_type) (string_of_type value_type));
    
    (* Check if assigning to a matrix with integer indices *)
    (match (matrix_type, row_type, col_type, value_type) with
     | (Matrix(m, n), Int, Int, Float) -> 
         (* Try to check bounds if we know the matrix dimensions *)
         (match (row_expr, col_expr) with
          | (Number r, Number c) when (m > 0 && r >= m) || (n > 0 && c >= n) ->
              debug (Printf.sprintf "ERROR: Indices [%d,%d] out of bounds for matrix of size %dx%d" r c m n);
              raise (Wrong expr)
          | _ -> 
              debug "Valid matrix index assignment";
              matrix_type)  (* Return the matrix type *)
     | (_, Int, Int, Float) -> 
         debug "ERROR: Trying to index-assign a non-matrix";
         raise (Wrong expr)
     | (Matrix _, _, _, Float) -> 
         debug "ERROR: Matrix indices must be integers";
         raise (Wrong expr)
     | (Matrix _, Int, Int, _) -> 
         debug "ERROR: Matrix element must be a float";
         raise (Wrong expr)
     | _ -> 
         debug "ERROR: Invalid matrix index assignment";
         raise (Wrong expr)))
| UninitVector(size_expr) ->
    debug "Checking uninitialized vector declaration";
    let size_type = type_of env size_expr in
    if size_type <> Int then
      (debug "ERROR: Vector size must be an integer";
       raise (Wrong expr))
    else
      (match size_expr with
       | Number n ->
           if n <= 0 then
             (debug "ERROR: Vector size must be positive";
              raise (Wrong expr))
           else
             Vector n
       | _ -> Vector(-1))  (* Unknown size at compile time *)

| UninitMatrix(rows_expr, cols_expr) ->
    debug "Checking uninitialized matrix declaration";
    let rows_type = type_of env rows_expr in
    let cols_type = type_of env cols_expr in
    if rows_type <> Int || cols_type <> Int then
      (debug "ERROR: Matrix dimensions must be integers";
       raise (Wrong expr))
    else
      (match (rows_expr, cols_expr) with
       | (Number m, Number n) ->
           if m <= 0 || n <= 0 then
             (debug "ERROR: Matrix dimensions must be positive";
              raise (Wrong expr))
           else
             Matrix(m, n)
       | _ -> Matrix(-1, -1))          
  in
  debug (Printf.sprintf "Expression has type %s" (string_of_type result));
  result

let type_of env expr =
  let full_env = collect_declarations env expr in
  debug (Printf.sprintf "Complete collected environment: %s" (string_of_env full_env));
  
  type_of full_env expr
  
let empty_env = empty_env