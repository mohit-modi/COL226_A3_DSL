type types = Unit
            | Bool
            | Int
            | Float
            | IntVector of int
            | FloatVector of int
            | IntMatrix of int * int
            | FloatMatrix of int * int;;

type expr = 
T | F
| Var of string * types
| ConstI of int  
| ConstF of float
| ConstIV of int list
| ConstFV of float list
| ConstIM of int list list
| ConstFM of float list list
| Add of expr * expr
| Mul of expr * expr
| Sub of expr * expr
| Div of expr * expr
| Mod of expr * expr
| Abs of expr
| Eq of expr * expr
| Neq of expr * expr
| Lt of expr * expr
| Le of expr * expr
| Gt of expr * expr
| Ge of expr * expr
| And of expr * expr
| Or of expr * expr
| Not of expr
| Angle of expr * expr   
| Mag of expr
| Dim of expr
| Trans of expr
| Det of expr
| Assign of string * expr
| Dec of string * types
| DecWithAssign of string * types * expr
(* | TypeName of types *)
| Print of string
| InputStd 
| InputFile of string
| Cond of expr * expr * expr
| Seq of expr list
| ForLoop of string * expr * expr * expr
| WhileLoop of expr * expr
| ElementAccess of expr * expr * expr option
| ElementAssign of expr * expr * (expr option) * expr;;
(* need to check element access *)

exception Wrong of string * expr;;


(* Environment for variable types *)
(* type environment = (string * types) list *)
(* need to check for environment *)
(* Find variable type in environment *)
let rec lookup env var =
  match env with
  | [] -> raise (Failure ("Unbound variable: " ^ var))
  | (x, t)::rest -> if x = var then t else lookup rest var

(* Helper function to convert types to strings for error messages *)
let rec string_of_type = function
  | Unit -> "Unit"
  | Bool -> "Bool"
  | Int -> "Int"
  | Float -> "Float"
  | IntVector n -> "IntVector(" ^ string_of_int n ^ ")"
  | FloatVector n -> "FloatVector(" ^ string_of_int n ^ ")"
  | IntMatrix(r,c) -> "IntMatrix(" ^ string_of_int r ^ "," ^ string_of_int c ^ ")"
  | FloatMatrix(r,c) -> "FloatMatrix(" ^ string_of_int r ^ "," ^ string_of_int c ^ ")"

(* Type checker *)
let rec type_of env exp =
  match exp with
  (* Basic constants - These look good *)
  | T | F -> Bool
  | ConstI _ -> Int
  | ConstF _ -> Float
  | ConstIV v -> if v = [] then raise (Wrong ("Empty integer vector", exp)) else IntVector (List.length v)
  | ConstFV v -> if v = [] then raise (Wrong ("Empty float vector", exp)) else FloatVector (List.length v)
  | ConstIM m -> 
      if m = [] then raise (Wrong ("Empty integer matrix", exp)) else 
      let rows = List.length m in
      let cols = match m with [] -> 0 | h::_ -> List.length h in
      IntMatrix (rows, cols)
  | ConstFM m -> 
      if m = [] then raise (Wrong ("Empty float matrix", exp)) else 
      let rows = List.length m in
      let cols = match m with [] -> 0 | h::_ -> List.length h in
      FloatMatrix (rows, cols)
  
  (* Variable reference *)
  | Var(x, t) -> t 
  
  (* Arithmetic operations *)
  | Add (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | Int, Int -> Int
      | Float, Float -> Float
      | IntVector n1, IntVector n2 when n1 = n2 -> IntVector n1
      | FloatVector n1, FloatVector n2 when n1 = n2 -> FloatVector n1
      | IntMatrix(r1,c1), IntMatrix(r2,c2) when r1 = r2 && c1 = c2 -> IntMatrix(r1,c1)
      | FloatMatrix(r1,c1), FloatMatrix(r2,c2) when r1 = r2 && c1 = c2 -> FloatMatrix(r1,c1)
      | _, _ -> raise (Wrong ("Type mismatch in addition", exp)))

  | And (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | Bool, Bool -> Bool
      | _, _ -> raise (Wrong ("Type mismatch in logical AND", exp)))

  | Or (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | Bool, Bool -> Bool
      | _, _ -> raise (Wrong ("Type mismatch in logical OR", exp)))
  
  | Mul (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | Int, Int -> Int
      | Float, Float -> Float
      | Int, IntVector n | IntVector n, Int -> IntVector n
      | Float, FloatVector n | FloatVector n, Float -> FloatVector n
      | Int, IntMatrix(r,c) | IntMatrix(r,c), Int -> IntMatrix(r,c)
      | Float, FloatMatrix(r,c) | FloatMatrix(r,c), Float -> FloatMatrix(r,c)
      (* Add proper matrix-matrix multiplication *)
      | IntMatrix(r1,c1), IntMatrix(r2,c2) when c1 = r2 -> IntMatrix(r1,c2)
      | FloatMatrix(r1,c1), FloatMatrix(r2,c2) when c1 = r2 -> FloatMatrix(r1,c2)
      | IntVector n, IntVector m when n = m -> Int  (* Dot product of vectors *)
      | FloatVector n, FloatVector m when n = m -> Float
      | IntVector n, IntMatrix(r,c) when n = r -> IntVector c  (* Vector-matrix multiplication *)
      | FloatVector n, FloatMatrix(r,c) when n = r -> FloatVector c
      (* | IntMatrix(r,c), IntVector n when c = 1 -> IntMatrix (r,n)  (* Matrix-vector multiplication *)
      | FloatMatrix(r,c), FloatVector n when c = 1 -> FloatMatrix (r,n) *)
      | _, _ -> raise (Wrong ("Type mismatch in multiplication - incompatible dimensions", exp)))
  
  | Sub (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | Int, Int -> Int
      | Float, Float -> Float
      | IntVector n1, IntVector n2 when n1 = n2 -> IntVector n1
      | FloatVector n1, FloatVector n2 when n1 = n2 -> FloatVector n1
      | IntMatrix(r1,c1), IntMatrix(r2,c2) when r1 = r2 && c1 = c2 -> IntMatrix(r1,c1)
      | FloatMatrix(r1,c1), FloatMatrix(r2,c2) when r1 = r2 && c1 = c2 -> FloatMatrix(r1,c1)
      | _, _ -> raise (Wrong ("Type mismatch in subtraction", exp)))
  
  | Div (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | Int, Int -> Int  (* Integer division *)
      | Float, Float -> Float
      | _, _ -> raise (Wrong ("Type mismatch in division", exp)))
  
  | Mod (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | Int, Int -> Int
      | _, _ -> raise (Wrong ("Type mismatch in modulus", exp)))
      
  | Abs a ->
      let t = type_of env a in
      (match t with
      | Int -> Int
      | Float -> Float
      | _ -> raise (Wrong ("Type mismatch in absolute value", exp)))
  
  (* Comparison operations - all return Bool *)
  | Eq (a1, a2) | Neq (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | Bool, Bool | Int, Int | Float, Float -> Bool
      | FloatVector n1, FloatVector n2 when n1 = n2 -> Bool
      | IntMatrix(r1,c1), IntMatrix(r2,c2) when r1 = r2 && c1 = c2 -> Bool
      | FloatMatrix(r1,c1), FloatMatrix(r2,c2) when r1 = r2 && c1 = c2 -> Bool
      | _, _ -> raise (Wrong ("Type mismatch in equality/inequality comparison", exp)))

  | Lt (a1, a2) | Le (a1, a2) | Gt (a1, a2) | Ge (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | Int, Int | Float, Float -> Bool
      | _, _ -> raise (Wrong ("Comparison operators only work on Int or Float values", exp)))

  
  (* Boolean operations *)
  | Not a ->
      let t = type_of env a in
      (match t with
      | Bool -> Bool
      | _ -> raise (Wrong ("NOT operation requires boolean operand", exp)))
  
  | Angle (a1, a2) ->
      let t1 = type_of env a1 in
      let t2 = type_of env a2 in
      (match t1, t2 with
      | IntVector n1, IntVector n2 when n1 = n2 -> Float  (* Angle always returns float *)
      | FloatVector n1, FloatVector n2 when n1 = n2 -> Float
      | _, _ -> raise (Wrong ("ANGLE operation requires vectors of same dimension", exp)))
  
  | Mag a ->
      let t = type_of env a in
      (match t with
      (* | Int -> Int
      | Float -> Float *)
      | IntVector _ -> Float
      | FloatVector _ -> Float
      | _ -> raise (Wrong ("MAG operation not defined for this type", exp)))
  
  | Dim a ->
      let t = type_of env a in
      (match t with
      | IntVector _ | FloatVector _ -> Int
      | IntMatrix(r,c) | FloatMatrix(r,c)  when r=c -> Int
      | _ -> raise (Wrong ("DIMENSION operation requires vector or matrix", exp)))
  
  | Trans a ->
      let t = type_of env a in
      (match t with
      | IntMatrix(r,c) -> IntMatrix(c,r)
      | FloatMatrix(r,c) -> FloatMatrix(c,r)
      | _ -> raise (Wrong ("TRANSPOSE operation requires matrix", exp)))
  
  | Det a ->
      let t = type_of env a in
      (match t with
      | IntMatrix(r,c) when r = c -> Int
      | FloatMatrix(r,c) when r = c -> Float
      | _ -> raise (Wrong ("DETERMINANT operation requires square matrix", exp)))
  
  (* Variable declarations and assignments *)
  | Assign (x, e) ->
      let var_type = lookup env x in
      let expr_type = type_of env e in
      if var_type = expr_type then Unit
      else raise (Wrong ("Type mismatch in assignment - expected " ^ 
                          string_of_type var_type ^ " got " ^ 
                          string_of_type expr_type, exp))
  
  | Dec (x, t) -> Unit
  
  | DecWithAssign (x, t, e) ->
    (match e with
     | InputFile _ -> 
         (* For Input operations, trust the declared type *)
         Unit
     | _ ->
         (* For other expressions, check type compatibility *)
         let expr_type = type_of env e in
         if t = expr_type then Unit
         else raise (Wrong ("Type mismatch in declaration with assignment - expected " ^ 
                            string_of_type t ^ " got " ^ 
                            string_of_type expr_type, exp)))
  
  (* | TypeName t -> t *)
  
  (* I/O operations *)
  | Print _ -> Unit
  | InputStd -> 
      (* This should be updated to return the appropriate type based on context *)
      raise (Wrong ("InputStd must be used in an assignment context", exp))
  
  | InputFile filename -> 
      (* For input operations, we'll assume the type is determined by the context *)
      (* The parser should have already set up the declaration with the right type *)
      Unit  (* Default for standalone expressions, will be overridden in DecWithAssign *)
  
  (* Control flow *)
  | Cond (cond, e1, e2) ->
      if type_of env cond = Bool then
        let t1 = type_of env e1 in
        let t2 = type_of env e2 in
        if t1 = t2 then Unit
        else raise (Wrong ("Type mismatch in conditional branches", exp))
      else raise (Wrong ("Condition must be boolean", exp))
  (* In sequencing I am not type checking every sequence  and sequencing should have type unit*)
  | Seq exprs ->
      (match exprs with
      | [] -> Unit
      | h::t -> if type_of env h = Unit then type_of env (Seq t) else raise (Wrong ("Command type mismatch in sequencing",h)) )  (* Type of sequence is type of last expression *)
  
  | ForLoop (iterator, start, end_expr, body) ->
      (* Check that start and end are integers *)
      let start_type = type_of env start in
      let end_type = type_of env end_expr in
      if start_type = Int && end_type = Int then
        (* Add iterator to environment as Int *)
        let loop_env = (iterator, Int)::env in
        (* Type check the body in the extended environment *)
        let _ = type_of loop_env body in
        Unit
      else raise (Wrong ("For loop bounds must be integers", exp))
  
  | WhileLoop (cond, body) ->
      (* Check condition is boolean *)
      let cond_type = type_of env cond in
      if cond_type = Bool then
        let _ = type_of env body in
        Unit
      else raise (Wrong ("While loop condition must be boolean", exp))
      (* Doubt in Loop checking *)

| ElementAccess (arr, idx, None) ->
(match type_of env arr with
    | IntVector _ -> Int
    | FloatVector _ -> Float
    | IntMatrix (_, cols) -> IntVector cols  (* Return vector type for matrix[i] *)
    | FloatMatrix (_, cols) -> FloatVector cols  (* Return vector type for matrix[i] *)
    | _ -> raise (Wrong ("Expected vector or matrix for element access", exp)))

  | ElementAccess(arr, row, Some col) ->
      let arr_type = type_of env arr in
      let row_type = type_of env row in
      let col_type = type_of env col in
      if row_type <> Int || col_type <> Int then
        raise (Wrong ("Matrix indices must be integers", exp))
      else
        (match arr_type with
         | IntMatrix _ -> Int
         | FloatMatrix _ -> Float
         | _ -> raise (Wrong ("Element access requires a matrix type, got " ^ string_of_type arr_type, exp)))
    | ElementAssign (arr, idx, None, value) ->
        (* Handle vector assignment *)
        (match type_of env arr, type_of env value with
            | IntVector n, Int -> Unit  (* Return the vector type *)
            | FloatVector n, Float -> Unit
            | IntMatrix (rows, cols), IntVector cols' when cols = cols' -> 
                (* Assign a row to a matrix *)
                Unit
            | t1, t2 -> raise (Wrong ("Type mismatch in vector element assignment: " ^ 
                                    string_of_type t1 ^ " and " ^ string_of_type t2, exp)))
    
    | ElementAssign (arr, row_idx, Some col_idx, value) ->
        (* Handle matrix element assignment *)
        (match type_of env arr, type_of env value with
            | IntMatrix (rows, cols), Int -> Unit
            | FloatMatrix (rows, cols), Float -> Unit
            | t1, t2 -> raise (Wrong ("Type mismatch in matrix element assignment: " ^ 
                                    string_of_type t1 ^ " and " ^ string_of_type t2, exp)))
;;


