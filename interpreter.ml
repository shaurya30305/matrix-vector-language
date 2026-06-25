 
exception DimensionError
open Ast  
exception RuntimeError of string             
type vector = float list 
let epsilon = 0.000001   
type type_decl_data = { var: string; typ: string; value: string }

(* Record for Assignment nodes *)
type assignment_data = { var: string; value: string }

(* Record for BinaryOp nodes *)
type binary_op_data = { left: string; op: string; right: string }

(* Record for UnaryOp nodes *)
type unary_op_data = { op: string; expr: string }

(* Record for IfThenElse nodes *)
type if_then_else_data = { condition: string; then_expr: string; else_expr: string }

(* Record for While nodes *)
type while_data = { condition: string; body: string }

(* Record for For nodes *)
type for_data = { var: string; init: string; limit: string; body: string }
let create n x : vector = 
  if (n < 1) then raise DimensionError 
  else 
    let rec create_helper n x =
      match n with 
      | 1 -> [x]
      | _ -> x :: (create_helper (n-1) x)
    in create_helper n x
let rec dim (v : vector) = match v with 
  | [] -> 0 
  | _::xs -> 1 + dim xs

let rec is_zero (v: vector) = match v with 
  | [] -> raise DimensionError
  | [x] -> (x < epsilon) && (x > 0. -. epsilon)
  | x::xs -> ((x < epsilon) && (x > 0. -. epsilon)) && is_zero xs

let unit n j : vector = 
  if (j < 1 || j > n) then raise DimensionError 
  else
    let rec unit_helper n j =
      match j with 
      | 1 -> 1. :: (if (n = 1) then [] else create (n-1) 0.)
      | _ -> 0. :: (unit_helper (n-1) (j-1))
    in unit_helper n j

let rec inv v : vector = match v with 
  | [] -> []
  | x::xs -> (0. -. x) :: inv xs
  
let scale c (v: vector) : vector = 
  List.map (fun x -> c *. x) v

let rec addv v1 v2 = 
  if dim v1 != dim v2 then raise DimensionError 
  else
    match (v1,v2) with 
    | [],[] -> raise DimensionError
    | x::[], y::[] -> (x +. y) :: []
    | x::xs, y::ys -> (x +. y) :: (addv xs ys)
    | _,_ -> raise DimensionError

let dot_prod v1 v2 = 
  if (dim v1 != dim v2) then raise DimensionError 
  else 
    let rec help acc v1 v2 = 
      match (v1,v2) with 
      | [],[] -> raise DimensionError
      | x::[], y::[] -> acc +. x *. y
      | x::xs,y::ys -> help ((x *. y) +. acc) xs ys
      | _,_ -> raise DimensionError
    in help 0. v1 v2

let length v = 
  let l2 = 
    let rec adder = function
      | [] -> raise DimensionError
      | x::[] -> (x *. x)      
      | x::xs -> (x *. x) +. adder xs
    in adder v
  in 
  match v with 
  | [x] -> abs_float x
  | _ -> Float.sqrt l2

(* Additional matrix operations *)
type matrix = float list list

(* Calculate matrix dimensions (rows, cols) *)
let matrix_dim (m : matrix) : int * int =
  if m = [] then (0, 0)
  else (List.length m, List.length (List.hd m))

(* Matrix addition *)
let add_matrices (m1 : matrix) (m2 : matrix) : matrix =
  let (rows1, cols1) = matrix_dim m1 in
  let (rows2, cols2) = matrix_dim m2 in
  if rows1 <> rows2 || cols1 <> cols2 then
    raise DimensionError
  else
    List.map2 (fun row1 row2 -> List.map2 ( +. ) row1 row2) m1 m2

(* Matrix multiplication *)
let mul_matrices (m1 : matrix) (m2 : matrix) : matrix =
  let (rows1, cols1) = matrix_dim m1 in
  let (rows2, cols2) = matrix_dim m2 in
  if cols1 <> rows2 then
    raise DimensionError
  else
    let get_col m j = List.map (fun row -> List.nth row j) m in
    let dot_product row col = 
      List.fold_left2 (fun acc a b -> acc +. (a *. b)) 0.0 row col in
    
    List.init rows1 (fun i ->
      let row = List.nth m1 i in
      List.init cols2 (fun j ->
        let col = get_col m2 j in
        dot_product row col
      )
    )

(* Matrix transpose *)
let transpose (m : matrix) : matrix =
  match m with
  | [] -> []
  | _ ->
      let cols = List.length (List.hd m) in
      let rows = List.length m in
      List.init cols (fun j ->
        List.init rows (fun i ->
          List.nth (List.nth m i) j
        )
      )

(* Vector cross product (for 3D vectors) *)
let cross_product (v1 : vector) (v2 : vector) : vector =
  if dim v1 <> 3 || dim v2 <> 3 then
    raise DimensionError
  else
    let x1, y1, z1 = List.nth v1 0, List.nth v1 1, List.nth v1 2 in
    let x2, y2, z2 = List.nth v2 0, List.nth v2 1, List.nth v2 2 in
    [
      y1 *. z2 -. z1 *. y2;
      z1 *. x2 -. x1 *. z2;
      x1 *. y2 -. y1 *. x2
    ]

(* Matrix magnitude (Frobenius norm) *)
let matrix_magnitude (m : matrix) : float =
  let sum_squares = 
    List.fold_left (fun acc row ->
      acc +. List.fold_left (fun acc' x -> acc' +. x *. x) 0.0 row
    ) 0.0 m
  in
  sqrt sum_squares

(* Value types for our interpreter *)
type value =
  | IntVal of int
  | FloatVal of float
  | BoolVal of bool
  | VectorVal of float list
  | MatrixVal of float list list
  | TupleVal of value * value
  | UnitVal

(* Environment to store variables *)
module StringMap = Map.Make(String)
type environment = (string * value) list
let rec lookup (env : environment) (var : string) : value =
  match env with
  | [] -> raise (RuntimeError ("Undefined variable: " ^ var))
  | (name, value) :: rest ->
      if name = var then value
      else lookup rest var
let rec addvar var value env = (var,value) :: env


(* Helper functions for value conversion *)
let float_of_value = function
  | IntVal i -> float_of_int i
  | FloatVal f -> f
  | _ -> raise (RuntimeError "Expected numeric value")

let vector_of_value = function
  | VectorVal v -> v
  | _ -> raise (RuntimeError "Expected vector value")

let matrix_of_value = function
  | MatrixVal m -> m
  | _ -> raise (RuntimeError "Expected matrix value")

let bool_of_value = function
  | BoolVal b -> b
  | _ -> raise (RuntimeError "Expected boolean value")
(* Add this function to interpreter.ml *)
let rec calculate_determinant (matrix : float list list) : float =
  let rows = List.length matrix in
  if rows = 0 then 0.0 (* Empty matrix *)
  else 
    let cols = List.length (List.hd matrix) in
    if rows <> cols then
      raise (RuntimeError "Determinant requires a square matrix")
    else if rows = 1 then
      List.hd (List.hd matrix) (* 1x1 matrix *)
    else if rows = 2 then
      (* 2x2 matrix: ad - bc *)
      let a = List.hd (List.hd matrix) in
      let b = List.hd (List.tl (List.hd matrix)) in
      let c = List.hd (List.hd (List.tl matrix)) in
      let d = List.hd (List.tl (List.hd (List.tl matrix))) in
      a *. d -. b *. c
    else
      (* For larger matrices, use cofactor expansion along first row *)
      let rec get_minor i j mat =
        List.mapi (fun row_idx row ->
          if row_idx <> i then
            List.mapi (fun col_idx elem ->
              if col_idx <> j then Some elem else None
            ) row |> List.filter_map (fun x -> x)
          else []
        ) mat |> List.filter (fun row -> row <> [])
      in
      
      (* Cofactor expansion along first row *)
      List.mapi (fun j elem ->
        let minor = get_minor 0 j matrix in
        let cofactor = calculate_determinant minor in
        let sign = if j mod 2 = 0 then 1.0 else -1.0 in
        sign *. elem *. cofactor
      ) (List.hd matrix)
      |> List.fold_left (+.) 0.0
(* The main variable evaluation function *)
let rec variableeval (env : environment) (expr : Ast.expr) : value =
  match expr with
  | Number n -> IntVal n
  | Float f -> FloatVal f
  | Boolean b -> BoolVal b
  | Identifier id -> 
      (try lookup env id
       with Not_found -> raise (RuntimeError ("Undefined variable: " ^ id)))
  
  | Vector elements ->
      (* Convert all elements to float *)
      let float_elements = List.map (fun e -> 
        match variableeval env e with
        | IntVal i -> float_of_int i
        | FloatVal f -> f
        | _ -> raise (RuntimeError "Vector elements must be numeric")
      ) elements in
      VectorVal float_elements
  
  | Matrix rows ->
    (* Convert all elements to float list list *)
    let float_rows = List.map (fun row_elements ->
      (* Each row_elements is a list of expressions *)
      List.map (fun e ->
        match variableeval env e with
        | IntVal i -> float_of_int i
        | FloatVal f -> f
        | _ -> raise (RuntimeError "Matrix elements must be numeric")
      ) row_elements
    ) rows in
    MatrixVal float_rows
  (* Binary operations *)
  | BinaryOp(left, op, right) ->
      (let left_val = variableeval env left in
      let right_val = variableeval env right in
      
      match (op, left_val, right_val) with
      (* Numeric operations *)
      | (PlusN, IntVal a, IntVal b) -> IntVal (a + b)
      | (PlusN, FloatVal a, FloatVal b) -> FloatVal (a +. b)
      | (PlusN, IntVal a, FloatVal b) -> FloatVal (float_of_int a +. b)
      | (PlusN, FloatVal a, IntVal b) -> FloatVal (a +. float_of_int b)
      
      | (MinusN, IntVal a, IntVal b) -> IntVal (a - b)
      | (MinusN, FloatVal a, FloatVal b) -> FloatVal (a -. b)
      | (MinusN, IntVal a, FloatVal b) -> FloatVal (float_of_int a -. b)
      | (MinusN, FloatVal a, IntVal b) -> FloatVal (a -. float_of_int b)
      
      | (TimesN, IntVal a, IntVal b) -> IntVal (a * b)
      | (TimesN, FloatVal a, FloatVal b) -> FloatVal (a *. b)
      | (TimesN, IntVal a, FloatVal b) -> FloatVal (float_of_int a *. b)
      | (TimesN, FloatVal a, IntVal b) -> FloatVal (a *. float_of_int b)
      
      | (DivN, IntVal a, IntVal b) -> 
          if b = 0 then raise (RuntimeError "Division by zero")
          else IntVal (a / b)
      | (DivN, FloatVal a, FloatVal b) -> 
          if b = 0.0 then raise (RuntimeError "Division by zero")
          else FloatVal (a /. b)
      | (DivN, IntVal a, FloatVal b) -> 
          if b = 0.0 then raise (RuntimeError "Division by zero")
          else FloatVal (float_of_int a /. b)
      | (DivN, FloatVal a, IntVal b) -> 
          if b = 0 then raise (RuntimeError "Division by zero")
          else FloatVal (a /. float_of_int b)
      
      | (RemN, IntVal a, IntVal b) -> 
          if b = 0 then raise (RuntimeError "Modulo by zero")
          else IntVal (a mod b)
      
      (* Vector operations *)
      | (AddV, VectorVal a, VectorVal b) -> 
          begin
            try VectorVal (addv a b)
            with DimensionError -> raise (RuntimeError "Vector dimensions must match for addition")
          end
      
      | (DotMulV, VectorVal a, VectorVal b) -> 
          begin
            try FloatVal (dot_prod a b)
            with DimensionError -> raise (RuntimeError "Vector dimensions must match for dot product")
          end
      
      | (CrossMulV, VectorVal a, VectorVal b) -> 
          begin
            try VectorVal (cross_product a b)
            with DimensionError -> raise (RuntimeError "Cross product requires 3D vectors")
          end
      
      (* Matrix operations *)
      | (AddM, MatrixVal a, MatrixVal b) -> 
          begin
            try MatrixVal (add_matrices a b)
            with DimensionError -> raise (RuntimeError "Matrix dimensions must match for addition")
          end
      
      | (MulM, MatrixVal a, MatrixVal b) -> 
          begin
            try MatrixVal (mul_matrices a b)
            with DimensionError -> raise (RuntimeError "Incompatible matrix dimensions for multiplication")
          end
      
      (* Comparison operations *)
      | (Equals, IntVal a, IntVal b) -> BoolVal (a = b)
      | (Equals, FloatVal a, FloatVal b) -> BoolVal (abs_float (a -. b) < epsilon)
      | (Equals, BoolVal a, BoolVal b) -> BoolVal (a = b)
      | (Equals, IntVal a, FloatVal b) -> BoolVal (abs_float (float_of_int a -. b) < epsilon)
      | (Equals, FloatVal a, IntVal b) -> BoolVal (abs_float (a -. float_of_int b) < epsilon)
      
      | (Gt, IntVal a, IntVal b) -> BoolVal (a > b)
      | (Gt, FloatVal a, FloatVal b) -> BoolVal (a > b)
      | (Gt, IntVal a, FloatVal b) -> BoolVal (float_of_int a > b)
      | (Gt, FloatVal a, IntVal b) -> BoolVal (a > float_of_int b)
      
      | (Lt, IntVal a, IntVal b) -> BoolVal (a < b)
      | (Lt, FloatVal a, FloatVal b) -> BoolVal (a < b)
      | (Lt, IntVal a, FloatVal b) -> BoolVal (float_of_int a < b)
      | (Lt, FloatVal a, IntVal b) -> BoolVal (a < float_of_int b)
      
      (* Boolean operations *)
      | (And, BoolVal a, BoolVal b) -> BoolVal (a && b)
      | (Or, BoolVal a, BoolVal b) -> BoolVal (a || b)
      
      | _ -> raise (RuntimeError ("Invalid binary operation between " ^ 
                                  (string_of_expr left) ^ " and " ^ 
                                  (string_of_expr right))))
  
  (* Unary operations *)
  | UnaryOp(op, expr) ->
      (let val_expr = variableeval env expr in
      
      match (op, val_expr) with
      | (Transpose, MatrixVal m) -> 
          MatrixVal (transpose m)
      
      | (Dimension, VectorVal v) -> 
          IntVal (dim v)
      
      | (Dimension, MatrixVal m) ->
          let (rows, cols) = matrix_dim m in
          TupleVal (IntVal rows, IntVal cols)
      
      | (Magnitude, VectorVal v) -> 
          begin
            try FloatVal (length v)
            with DimensionError -> raise (RuntimeError "Cannot calculate magnitude of empty vector")
          end
      
      | (Magnitude, MatrixVal m) -> 
          let det = calculate_determinant m in
          FloatVal det
      
      | _ -> raise (RuntimeError ("Invalid unary operation: " ^ (string_of_uop op))))

  (* Control flow, assignment, blocks, etc. *)
  | IfThenElse(condition, then_expr, else_expr) ->
      let cond_val = variableeval env condition in
      begin
        match cond_val with
        | BoolVal true -> variableeval env then_expr
        | BoolVal false -> variableeval env else_expr
        | _ -> raise (RuntimeError "Condition must evaluate to a boolean")
      end
  
  | While(condition, body) ->
      let rec loop env =
        let cond_val = variableeval env condition in
        match cond_val with
        | BoolVal true -> 
            let _ = variableeval env body in
            loop env
        | BoolVal false -> UnitVal
        | _ -> raise (RuntimeError "Condition must evaluate to a boolean")
      in
      loop env
  
  | For(var, init, limit, body) ->
      let init_val = variableeval env init in
      let limit_val = variableeval env limit in
      
      let start = match init_val with
        | IntVal i -> i
        | _ -> raise (RuntimeError "For loop init must be an integer")
      in
      
      let end_val = match limit_val with
        | IntVal i -> i
        | _ -> raise (RuntimeError "For loop limit must be an integer")
      in
      
      let rec loop i env =
        if i <= end_val then
          let loop_env = addvar var (IntVal i) env in
          let _ = variableeval loop_env body in
          loop (i + 1) env
        else
          UnitVal
      in
      loop start env
  
  | Assignment(var, expr_val) ->
      let value = variableeval env expr_val in
      let _ = addvar var value env in
      value
  
  | TypeDecl(var, _, expr_val) ->
      let value = variableeval env expr_val in
      let _ = addvar var value env in
      value
  
  | Print(None) -> 
      print_endline "";
      UnitVal
  
  | Print(Some expr) ->
      let value = variableeval env expr in
      print_value value;
      UnitVal
  
  | Input(prompt) ->
      (print_string ("Enter " ^ prompt ^ ": ");
      flush stdout;
      let input_str = 
        try 
          let line = read_line () in
          (* Print a confirmation to ensure we received the input *)
          (* Printf.printf "Received input: %s\n" line; *)
          line
        with End_of_file -> 
          (* Instead of providing default values, make sure the error is visible *)
          raise (RuntimeError "No input provided (End_of_file encountered)")
      in
      match prompt with
      | "int" -> 
          (try IntVal (int_of_string input_str)
           with Failure _ -> raise (RuntimeError "Invalid integer input"))
      | "float" -> 
          (try FloatVal (float_of_string input_str)
           with Failure _ -> raise (RuntimeError "Invalid float input"))
      | "boolean" ->
          (match String.lowercase_ascii (String.trim input_str) with
           | "true" -> BoolVal true
           | "false" -> BoolVal false
           | _ -> raise (RuntimeError "Invalid boolean input (use 'true' or 'false')"))
      | "vector" ->
          (try
             (* Parse vector input in format [1,2,3] or [1, 2, 3] *)
             let trimmed = String.trim input_str in
             if not (String.starts_with ~prefix:"[" trimmed && String.ends_with ~suffix:"]" trimmed) then
               raise (RuntimeError "Vector must be in format [x1, x2, ...]")
             else
               let content = String.sub trimmed 1 (String.length trimmed - 2) in
               if content = "" then
                 VectorVal []
               else
                 let elements = List.map String.trim (String.split_on_char ',' content) in
                 let values = List.map float_of_string elements in
                 VectorVal values
           with
           | Failure _ -> raise (RuntimeError "Invalid vector input")
           | Invalid_argument _ -> raise (RuntimeError "Invalid vector format"))
      | "matrix" ->
          raise (RuntimeError "Matrix input not supported yet")
      | _ -> 
          (* Default to float for backward compatibility *)
          (try FloatVal (float_of_string input_str)
           with Failure _ -> raise (RuntimeError ("Invalid input for type: " ^ prompt))))
  
  | Block(expr) -> 
      variableeval env expr
  
  | Sequence(expr1, expr2) ->
      let _ = variableeval env expr1 in
      variableeval env expr2
  
  | TupleExpr(first, second) ->
      let first_val = variableeval env first in
      let second_val = variableeval env second in
      TupleVal(first_val, second_val)
  
  | First(expr) ->
      (let tuple_val = variableeval env expr in
      match tuple_val with
      | TupleVal(a, _) -> a
      | _ -> raise (RuntimeError "Expected a tuple"))
  
  | Second(expr) ->
      (let tuple_val = variableeval env expr in
      match tuple_val with
      | TupleVal(_, b) -> b
      | _ -> raise (RuntimeError "Expected a tuple"))
  | VectorIndexed(vector_expr, index_expr) ->
    let vector_val = variableeval env vector_expr in
    let index_val = variableeval env index_expr in
    (match (vector_val, index_val) with
     | (VectorVal v, IntVal i) ->
         if i >= 0 && i < List.length v then
             FloatVal (List.nth v i)
         else
             raise (RuntimeError "Vector index out of bounds")
     | _ -> raise (RuntimeError "Invalid vector indexing"))

| MatrixIndexed(matrix_expr, row_expr, col_expr) ->
    let matrix_val = variableeval env matrix_expr in
    let row_val = variableeval env row_expr in
    let col_val = variableeval env col_expr in
    (match (matrix_val, row_val, col_val) with
     | (MatrixVal m, IntVal i, IntVal j) ->
         if i >= 0 && i < List.length m && 
            j >= 0 && j < List.length (List.nth m i) then
             FloatVal (List.nth (List.nth m i) j)
         else
             raise (RuntimeError "Matrix indices out of bounds")
     | _ -> raise (RuntimeError "Invalid matrix indexing"))
  | Parenthesized(expr) -> 
      variableeval env expr
  | UninitVector(size_expr) ->
      (let size_val = variableeval env size_expr in
      (match size_val with
       | IntVal size ->
           if size <= 0 then
             raise (RuntimeError "Vector size must be positive")
           else
             let zeros = List.init size (fun _ -> 0.0) in
             VectorVal zeros
       | _ -> raise (RuntimeError "Vector size must be an integer")))

  | UninitMatrix(rows_expr, cols_expr) ->
      (let rows_val = variableeval env rows_expr in
      let cols_val = variableeval env cols_expr in
      (match (rows_val, cols_val) with
       | (IntVal rows, IntVal cols) ->
           if rows <= 0 || cols <= 0 then
             raise (RuntimeError "Matrix dimensions must be positive")
           else
             let make_zeros_row () = List.init cols (fun _ -> 0.0) in
             let zeros_matrix = List.init rows (fun _ -> make_zeros_row ()) in
             MatrixVal zeros_matrix
       | _ -> raise (RuntimeError "Matrix dimensions must be integers")  ) )
and print_value = function
  | IntVal i -> print_endline (string_of_int i)
  | FloatVal f -> print_endline (string_of_float f)
  | BoolVal b -> print_endline (if b then "true" else "false")
  | VectorVal v -> 
      print_string "[";
      List.iteri (fun i x -> 
        print_string (string_of_float x);
        if i < List.length v - 1 then print_string ", "
      ) v;
      print_endline "]"
  | MatrixVal m ->
      print_endline "mat[";
      List.iter (fun row ->
        print_string "  [";
        List.iteri (fun i x -> 
          print_string (string_of_float x);
          if i < List.length row - 1 then print_string ", "
        ) row;
        print_endline "]"
      ) m;
      print_endline "]"
  | TupleVal(a, b) ->
      print_string "|";
      print_value a;
      print_string ", ";
      print_value b;
      print_endline "|"
  | UnitVal -> print_endline "()"

(* Helper function to convert the operation to string *)
and string_of_uop = function
  | Transpose -> "^T"
  | Dimension -> "^D"
  | Magnitude -> "||.||"
and string_of_bop = function 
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
(* Helper function to convert expression to string *)
and string_of_expr expr =
  match expr with
  | Number n -> string_of_int n
  | Float f -> string_of_float f
  | Boolean b -> if b then "true" else "false"
  | Identifier id -> id
  | _ -> "complex expression"

(* Main interpreter function *)
let interpret ast =
  let env = [] in
  try
    ignore (variableeval env ast);
    0 (* Success *)
  with
  | RuntimeError msg ->
      Printf.eprintf "Runtime Error: %s\n" msg;
      1 (* Error *)

let x = variableeval [] 
let rec envbuild (env : environment) (expr : Ast.expr) : environment =
  match expr with
  | TypeDecl(var, _, value_expr) ->
      let value = variableeval env value_expr in
      addvar var value env
  | Assignment(var, value_expr) ->
      let value = variableeval env value_expr in
      addvar var value env
  | Sequence(expr1, expr2) ->
      let env' = envbuild env expr1 in
      envbuild env' expr2
  | Block(expr) ->
      envbuild env expr
  | IfThenElse(condition, then_expr, else_expr) ->
      let cond_val = variableeval env condition in
      (match cond_val with
       | BoolVal true -> envbuild env then_expr
       | BoolVal false -> envbuild env else_expr
       | _ -> env)  (* If condition isn't boolean, don't change env *)
  | While(condition, body) ->
      let cond_val = variableeval env condition in
      (match cond_val with
       | BoolVal true -> 
           let env' = envbuild env body in
           envbuild env' expr  (* Recursively process until condition is false *)
       | _ -> env)
  
  | For(var, init, limit, body) ->
      let init_val = variableeval env init in
      let limit_val = variableeval env limit in
      
      let rec loop i env' =
        if i <= (match limit_val with IntVal n -> n | _ -> 0) then
          let loop_env = addvar var (IntVal i) env' in
          let after_body_env = envbuild loop_env body in
          loop (i + 1) after_body_env
        else
          env'
      in
      (match init_val with
       | IntVal start -> loop start env
       | _ -> env)  
  |   Print(None) ->
      print_endline "";
      env
  
  | Print(Some e) ->
      let v = variableeval env e in
      print_value v;
      env
  | VectorIndexAssignment(vector_expr, index_expr, value_expr) ->
    (match vector_expr with
     | Identifier var ->
         let vector_val = lookup env var in
         let index_val = variableeval env index_expr in
         let new_val = variableeval env value_expr in
         
         (match (vector_val, index_val, new_val) with
          | (VectorVal v, IntVal i, FloatVal f) ->
              if i >= 0 && i < List.length v then
                  let new_vec = 
                    List.mapi (fun idx elem -> if idx = i then f else elem) v
                  in
                  addvar var (VectorVal new_vec) env
              else
                  raise (RuntimeError "Vector index out of bounds")
          | _ -> raise (RuntimeError "Invalid vector assignment"))
     | _ -> raise (RuntimeError "Can only assign to a variable or indexed variable"))

| MatrixIndexAssignment(matrix_expr, row_expr, col_expr, value_expr) ->
    (match matrix_expr with
     | Identifier var ->
         let matrix_val = lookup env var in
         let row_val = variableeval env row_expr in
         let col_val = variableeval env col_expr in
         let new_val = variableeval env value_expr in
         
         (match (matrix_val, row_val, col_val, new_val) with
          | (MatrixVal m, IntVal i, IntVal j, FloatVal f) ->
              if i >= 0 && i < List.length m && 
                 j >= 0 && j < List.length (List.nth m i) then
                  let new_matrix = 
                    List.mapi (fun row_idx row ->
                      if row_idx = i then
                        List.mapi (fun col_idx elem ->
                          if col_idx = j then f else elem
                        ) row
                      else row
                    ) m
                  in
                  addvar var (MatrixVal new_matrix) env
              else
                  raise (RuntimeError "Matrix indices out of bounds")
          | _ -> raise (RuntimeError "Invalid matrix assignment"))
     | _ -> raise (RuntimeError "Can only assign to a variable or indexed variable"))
  | _ -> env

(* Function that takes initial environment and AST, returns final environment *)
let build_environment (initial_env : environment) (ast : Ast.expr) : environment =
  envbuild initial_env ast

(* Helper function to display the environment for debugging *)
let print_environment (env : environment) : unit =
  print_endline "Environment:";
  List.iter (fun (var, value) ->
    Printf.printf "  %s = " var;
    print_value value
  ) env
(* Type definitions *)
(* Main parser function *)
let rec parse_ast_string (s : string) : Ast.expr =
  if String.length s = 0 then
    raise (Failure "Empty AST string")
  else
    let match_prefix_and_parse patterns =
      let rec try_patterns = function
        | [] -> raise (Failure ("Unknown AST node: " ^ s))
        | (prefix, constructor) :: rest ->
            if String.starts_with ~prefix s then
              constructor()
            else
              try_patterns rest
      in try_patterns patterns
    in
    
    match_prefix_and_parse [
      "Sequence(", (fun () -> 
        let content = String.sub s 9 (String.length s - 10) in
        let parts = split_top_level_args content in
        if List.length parts < 2 then
          raise (Failure "Sequence needs at least two arguments")
        else
          Sequence(parse_ast_string (List.hd parts), parse_ast_string (List.nth parts 1))
      );
      
      "TypeDecl(", (fun () ->
        let content = String.sub s 9 (String.length s - 10) in
        let parts = extract_type_decl content in
        let data_type = match parts.typ with
          | "int" -> IntType
          | "float" -> FloatType
          | "boolean" -> BooleanType
          | "vector" -> VectorType
          | "matrix" -> MatrixType
          | _ -> raise (Failure ("Unknown type: " ^ parts.typ))
        in
        TypeDecl(parts.var, data_type, parse_ast_string parts.value)
      );
      
      "Assignment(", (fun () ->
        let content = String.sub s 11 (String.length s - 12) in
        let parts = extract_assignment content in
        Assignment(parts.var, parse_ast_string parts.value)
      );
      
      "BinaryOp(", (fun () ->
        let content = String.sub s 9 (String.length s - 10) in
        let parts = extract_binary_op content in
        let op = match parts.op with
          | "+" -> PlusN
          | "-" -> MinusN
          | "*" -> TimesN
          | "/" -> DivN
          | "%" -> RemN
          | "+v" -> AddV
          | "." -> DotMulV
          | "x" -> CrossMulV
          | "+m" -> AddM
          | "*m" -> MulM
          | "==" -> Equals
          | ">" -> Gt
          | "<" -> Lt
          | "^" -> And
          | "v" -> Or
          | _ -> raise (Failure ("Unknown operator: " ^ parts.op))
        in
        BinaryOp(parse_ast_string parts.left, op, parse_ast_string parts.right)
      );
      
      "UnaryOp(", (fun () ->
        let content = String.sub s 8 (String.length s - 9) in
        let parts = extract_unary_op content in
        let op = match parts.op with
          | "^T" -> Transpose
          | "^D" -> Dimension
          | "||.||" -> Magnitude
          | _ -> raise (Failure ("Unknown unary operator: " ^ parts.op))
        in
        UnaryOp(op, parse_ast_string parts.expr)
      );
      
      "Number(", (fun () ->
        let num_str = String.sub s 7 (String.length s - 8) in
        Number(int_of_string num_str)
      );
      
      "Float(", (fun () ->
        let float_str = String.sub s 6 (String.length s - 7) in
        Float(float_of_string float_str)
      );
      
      "Boolean(", (fun () ->
        let bool_str = String.sub s 8 (String.length s - 9) in
        Boolean(bool_str = "true")
      );
      
      "Identifier(", (fun () ->
        let id = String.sub s 11 (String.length s - 12) in
        let id_clean = String.trim (String.sub id 1 (String.length id - 2)) in
        Identifier(id_clean)
      );
      
      "Vector[", (fun () ->
        let content = String.sub s 7 (String.length s - 8) in
        let elements = split_vector_elements content in
        Vector(List.map parse_ast_string elements)
      );
      
      "Matrix[", (fun () ->
        let content = String.sub s 7 (String.length s - 8) in
        let rows = split_matrix_rows content in
        Matrix(List.map (fun row ->
          if String.starts_with ~prefix:"row[" row then
            let row_content = String.sub row 4 (String.length row - 5) in
            let elements = split_vector_elements row_content in
            List.map parse_ast_string elements
          else
            raise (Failure ("Expected row, got: " ^ row))
        ) rows)
      );
      
      "TupleExpr(", (fun () ->
        let content = String.sub s 10 (String.length s - 11) in
        let parts = split_top_level_args content in
        if List.length parts < 2 then
          raise (Failure "TupleExpr needs two arguments")
        else
          TupleExpr(parse_ast_string (List.hd parts), parse_ast_string (List.nth parts 1))
      );
      
      "First(", (fun () ->
        let content = String.sub s 6 (String.length s - 7) in
        First(parse_ast_string content)
      );
      
      "Second(", (fun () ->
        let content = String.sub s 7 (String.length s - 8) in
        Second(parse_ast_string content)
      );
      
      "Print(", (fun () ->
        let content = String.sub s 6 (String.length s - 7) in
        if content = "None" then
          Print(None)
        else
          Print(Some(parse_ast_string content))
      );
      
      "Block(", (fun () ->
        let content = String.sub s 6 (String.length s - 7) in
        Block(parse_ast_string content)
      );
      
      "IfThenElse(", (fun () ->
        let content = String.sub s 11 (String.length s - 12) in
        let parts = extract_if_then_else content in
        IfThenElse(
          parse_ast_string parts.condition, 
          parse_ast_string parts.then_expr, 
          parse_ast_string parts.else_expr
        )
      );
      
      "While(", (fun () ->
        let content = String.sub s 6 (String.length s - 7) in
        let parts = extract_while content in
        While(parse_ast_string parts.condition, parse_ast_string parts.body)
      );
      
      "For(", (fun () ->
        let content = String.sub s 4 (String.length s - 5) in
        let parts = extract_for content in
        For(parts.var, parse_ast_string parts.init, parse_ast_string parts.limit, parse_ast_string parts.body)
      );
      
      "Parenthesized(", (fun () ->
        let content = String.sub s 14 (String.length s - 15) in
        Parenthesized(parse_ast_string content)
      );
    ]

(* Helper functions for parsing *)

and extract_type_decl (content) : type_decl_data =
  (* Extract var="name", type=type, value=expr *)
  let lines = String.split_on_char '\n' content in
  let var_line = try List.find (fun s -> String.trim s |> String.starts_with ~prefix:"var=") lines
                 with Not_found -> raise (Failure "No var line in TypeDecl") in
  let type_line = try List.find (fun s -> String.trim s |> String.starts_with ~prefix:"type=") lines
                  with Not_found -> raise (Failure "No type line in TypeDecl") in
  let value_start_idx = try String.index content 'v' + 6 (* Skip "value=" *)
                         with Not_found -> raise (Failure "No value in TypeDecl") in
  let value_content = String.sub content value_start_idx (String.length content - value_start_idx) in
  
  let var = String.sub var_line (String.index var_line '=' + 1) (String.length var_line - String.index var_line '=' - 1) in
  let var_clean = String.trim (String.sub var 1 (String.length var - 2)) in (* Remove quotes *)
  
  let typ = String.sub type_line (String.index type_line '=' + 1) (String.length type_line - String.index type_line '=' - 1) in
  let typ_clean = String.trim typ in
  
  { var = var_clean; typ = typ_clean; value = value_content }

and extract_assignment (content) : assignment_data =
  (* Extract var="name", value=expr *)
  let lines = String.split_on_char '\n' content in
  let var_line = try List.find (fun s -> String.trim s |> String.starts_with ~prefix:"var=") lines
                 with Not_found -> raise (Failure "No var line in Assignment") in
  let value_start_idx = try String.index content 'v' + 6 (* Skip "value=" *)
                         with Not_found -> raise (Failure "No value in Assignment") in
  let value_content = String.sub content value_start_idx (String.length content - value_start_idx) in
  
  let var = String.sub var_line (String.index var_line '=' + 1) (String.length var_line - String.index var_line '=' - 1) in
  let var_clean = String.trim (String.sub var 1 (String.length var - 2)) in (* Remove quotes *)
  
  { var = var_clean; value = value_content }

and extract_binary_op content : binary_op_data =
  (* Extract left=expr, op=op, right=expr *)
  let lines = String.split_on_char '\n' content in
  
  (* Find the line with "op=" *)
  let op_line = try List.find (fun s -> String.trim s |> String.starts_with ~prefix:"op=") lines
                with Not_found -> raise (Failure "No op line in BinaryOp") in
  
  (* Extract the operator *)
  let op = String.sub op_line (String.index op_line '=' + 1) (String.length op_line - String.index op_line '=' - 1) in
  let op_clean = String.trim op in
  
  (* Split the content around the op line to get left and right expressions *)
  let parts = String.split_on_char '\n' content in
  let left_parts = ref [] in
  let right_parts = ref [] in
  let is_right = ref false in
  
  List.iter (fun line ->
    if String.trim line |> String.starts_with ~prefix:"op=" then
      is_right := true
    else if !is_right then
      right_parts := line :: !right_parts
    else
      left_parts := line :: !left_parts
  ) parts;
  
  let left_content = String.concat "\n" (List.rev !left_parts) in
  let right_content = String.concat "\n" (List.rev !right_parts) in
  
  (* Clean up the left and right contents to extract just the expressions *)
  let left_clean = if String.contains left_content '=' then
                    String.sub left_content (String.index left_content '=' + 1) 
                              (String.length left_content - String.index left_content '=' - 1)
                   else left_content in
  
  let right_clean = right_content in
  
  { left = left_clean; op = op_clean; right = right_clean }

and extract_unary_op content : unary_op_data =
  (* Extract op=op, expr=expr *)
  let parts = String.split_on_char ',' content in
  if List.length parts < 2 then
    raise (Failure "Unary operator needs two parts")
  else
    let op_part = List.hd parts in
    let expr_part = String.concat "," (List.tl parts) in
    
    let op = String.sub op_part (String.index op_part '=' + 1) (String.length op_part - String.index op_part '=' - 1) in
    let op_clean = String.trim op in
    
    let expr = String.trim expr_part in
    
    { op = op_clean; expr = expr }

and extract_if_then_else (content) : if_then_else_data =
  (* Extract condition=expr, then=expr, else=expr *)
  let lines = String.split_on_char '\n' content in
  
  (* Find condition, then, and else lines *)
  let condition_start = 
    let rec find_idx i = function
      | [] -> raise (Failure "No condition in IfThenElse")
      | s::rest -> if String.trim s |> String.starts_with ~prefix:"condition=" then i
                   else find_idx (i+1) rest
    in find_idx 0 lines
  in

  let then_start = 
    let rec find_idx i = function
      | [] -> raise (Failure "No then in IfThenElse")
      | s::rest -> if String.trim s |> String.starts_with ~prefix:"then=" then i
                   else find_idx (i+1) rest
    in find_idx 0 lines
  in

  let else_start = 
    let rec find_idx i = function
      | [] -> raise (Failure "No else in IfThenElse")
      | s::rest -> if String.trim s |> String.starts_with ~prefix:"else=" then i
                   else find_idx (i+1) rest
    in find_idx 0 lines
  in
  
  (* Extract condition, then, and else expressions *)
  let condition_lines = Array.sub (Array.of_list lines) condition_start (then_start - condition_start) in
  let condition_content = String.concat "\n" (Array.to_list condition_lines) in
  let condition_expr = String.sub condition_content (String.index condition_content '=' + 1) 
                                   (String.length condition_content - String.index condition_content '=' - 1) in
  
  let then_lines = Array.sub (Array.of_list lines) then_start (else_start - then_start) in
  let then_content = String.concat "\n" (Array.to_list then_lines) in
  let then_expr = String.sub then_content (String.index then_content '=' + 1) 
                               (String.length then_content - String.index then_content '=' - 1) in
  
  let else_lines = Array.sub (Array.of_list lines) else_start (List.length lines - else_start) in
  let else_content = String.concat "\n" (Array.to_list else_lines) in
  let else_expr = String.sub else_content (String.index else_content '=' + 1) 
                               (String.length else_content - String.index else_content '=' - 1) in
  
  { condition = condition_expr; then_expr = then_expr; else_expr = else_expr }

and extract_while content : while_data =
  (* Extract condition=expr, body=expr *)
  let lines = String.split_on_char '\n' content in
  
  (* Find condition and body lines *)
  let condition_start = 
    let rec find_idx i = function
      | [] -> raise (Failure "No condition in While")
      | s::rest -> if String.trim s |> String.starts_with ~prefix:"condition=" then i
                   else find_idx (i+1) rest
    in find_idx 0 lines
  in

  let body_start = 
    let rec find_idx i = function
      | [] -> raise (Failure "No body in While")
      | s::rest -> if String.trim s |> String.starts_with ~prefix:"body=" then i
                   else find_idx (i+1) rest
    in find_idx 0 lines
  in
  
  (* Extract condition and body expressions *)
  let condition_lines = Array.sub (Array.of_list lines) condition_start (body_start - condition_start) in
  let condition_content = String.concat "\n" (Array.to_list condition_lines) in
  let condition_expr = String.sub condition_content (String.index condition_content '=' + 1) 
                                  (String.length condition_content - String.index condition_content '=' - 1) in
  
  let body_lines = Array.sub (Array.of_list lines) body_start (List.length lines - body_start) in
  let body_content = String.concat "\n" (Array.to_list body_lines) in
  let body_expr = String.sub body_content (String.index body_content '=' + 1) 
                              (String.length body_content - String.index body_content '=' - 1) in
  
  { condition = condition_expr; body = body_expr }

and extract_for content : for_data =
  (* Extract var="name", init=expr, limit=expr, body=expr *)
  let parts = String.split_on_char ',' content in
  if List.length parts < 4 then
    raise (Failure "For needs four parts")
  else
    let var_part = List.hd parts in
    let init_part = List.nth parts 1 in
    let limit_part = List.nth parts 2 in
    let body_part = String.concat "," (List.tl (List.tl (List.tl parts))) in
    
    let var = String.trim var_part in
    let var_clean = String.sub var 1 (String.length var - 2) in (* Remove quotes *)
    
    let init = String.trim init_part in
    let limit = String.trim limit_part in
    let body = String.trim body_part in
    
    { var = var_clean; init = init; limit = limit; body = body }

and split_top_level_args s =
  (* Split a string on commas, but only at the top level of nesting *)
  let parts = ref [] in
  let current = ref "" in
  let depth = ref 0 in
  
  String.iter (fun c ->
    match c with
    | '(' -> 
        incr depth;
        current := !current ^ String.make 1 c
    | ')' -> 
        decr depth;
        current := !current ^ String.make 1 c
    | '[' -> 
        incr depth;
        current := !current ^ String.make 1 c
    | ']' -> 
        decr depth;
        current := !current ^ String.make 1 c
    | '{' -> 
        incr depth;
        current := !current ^ String.make 1 c
    | '}' -> 
        decr depth;
        current := !current ^ String.make 1 c
    | ',' ->
        if !depth = 0 then begin
          parts := !current :: !parts;
          current := ""
        end else
          current := !current ^ String.make 1 c
    | _ -> 
        current := !current ^ String.make 1 c
  ) s;
  
  if !current <> "" then
    parts := !current :: !parts;
  
  List.rev !parts

and split_vector_elements s =
  (* Split vector elements, each is an expression *)
  split_top_level_args s

and split_matrix_rows s =
  (* Split matrix rows, each is a row[...] *)
  split_top_level_args s