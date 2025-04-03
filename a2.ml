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
| ElementAccess of expr * expr * expr option;; 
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

  | ElementAccess(arr, idx, None) ->
      let arr_type = type_of env arr in
      let idx_type = type_of env idx in
      if idx_type <> Int then 
        raise (Wrong ("Vector index must be integer", exp))
      else
        (match arr_type with
         | IntVector _ -> Int
         | FloatVector _ -> Float
         | _ -> raise (Wrong ("Element access requires a vector type, got " ^ string_of_type arr_type, exp)))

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
;;


(* Runtime values *)
type value =
  | VUnit
  | VBool of bool
  | VInt of int
  | VFloat of float
  | VIntVector of int list
  | VFloatVector of float list
  | VIntMatrix of int list list
  | VFloatMatrix of float list list

(* Environment for storing variable values during execution *)
type value_env = (string * value) list

(* Helper function to convert values to strings for output *)
let rec string_of_value = function
  | VUnit -> "unit"
  | VBool b -> string_of_bool b
  | VInt i -> string_of_int i
  | VFloat f -> string_of_float f
  | VIntVector v -> 
      "[" ^ String.concat ", " (List.map string_of_int v) ^ "]"
  | VFloatVector v -> 
      "[" ^ String.concat ", " (List.map string_of_float v) ^ "]"
  | VIntMatrix m -> 
      "[" ^ String.concat "; " 
        (List.map (fun row -> "[" ^ String.concat ", " 
          (List.map string_of_int row) ^ "]") m) ^ "]"
  | VFloatMatrix m -> 
      "[" ^ String.concat "; " 
        (List.map (fun row -> "[" ^ String.concat ", " 
          (List.map string_of_float row) ^ "]") m) ^ "]"

(* Exception for runtime errors *)
exception RuntimeError of string

(* Lookup a variable in the value environment *)
let rec lookup_value env name =
  match env with
  | [] -> raise (RuntimeError ("Undefined variable: " ^ name))
  | (x, v)::rest -> if x = name then v else lookup_value rest name

(* Update a variable in the environment *)
let rec update_value env name value =
  match env with
  | [] -> [(name, value)]
  | (x, v)::rest -> 
      if x = name then (name, value)::rest 
      else (x, v)::(update_value rest name value)


(* Main evaluation function *)
let rec eval env expr =
    match expr with
    (* Basic constants *)
    | T -> env, VBool true
    | F -> env, VBool false
    | ConstI n -> env, VInt n
    | ConstF f -> env, VFloat f
    | ConstIV v -> env, VIntVector v
    | ConstFV v -> env, VFloatVector v
    | ConstIM m -> env, VIntMatrix m
    | ConstFM m -> env, VFloatMatrix m
    
    (* Variable lookup *)
    | Var (name, _) -> env, lookup_value env name
    
    (* Arithmetic operations *)
    | Add (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> env2, VInt (i1 + i2)
         | VFloat f1, VFloat f2 -> env2, VFloat (f1 +. f2)
         | VIntVector v1, VIntVector v2 -> 
             if List.length v1 = List.length v2 then
               env2, VIntVector (List.map2 (fun a b -> a + b) v1 v2)
             else raise (RuntimeError "Vector dimensions don't match for addition")
         | VFloatVector v1, VFloatVector v2 -> 
             if List.length v1 = List.length v2 then
               env2, VFloatVector (List.map2 (fun a b -> a +. b) v1 v2)
             else raise (RuntimeError "Vector dimensions don't match for addition")
         | VIntMatrix m1, VIntMatrix m2 -> 
             let r1 = List.length m1 in
             let r2 = List.length m2 in
             if r1 = r2 && r1 > 0 then
               let c1 = List.length (List.hd m1) in
               let c2 = List.length (List.hd m2) in
               if c1 = c2 then
                 env2, VIntMatrix (List.map2 (fun row1 row2 -> 
                   List.map2 (fun a b -> a + b) row1 row2) m1 m2)
               else raise (RuntimeError "Matrix dimensions don't match for addition")
             else raise (RuntimeError "Matrix dimensions don't match for addition")
         | VFloatMatrix m1, VFloatMatrix m2 -> 
             let r1 = List.length m1 in
             let r2 = List.length m2 in
             if r1 = r2 && r1 > 0 then
               let c1 = List.length (List.hd m1) in
               let c2 = List.length (List.hd m2) in
               if c1 = c2 then
                 env2, VFloatMatrix (List.map2 (fun row1 row2 -> 
                   List.map2 (fun a b -> a +. b) row1 row2) m1 m2)
               else raise (RuntimeError "Matrix dimensions don't match for addition")
             else raise (RuntimeError "Matrix dimensions don't match for addition")
         | _, _ -> raise (RuntimeError "Type mismatch in addition"))
    
    | Sub (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> env2, VInt (i1 - i2)
         | VFloat f1, VFloat f2 -> env2, VFloat (f1 -. f2)
         | VIntVector v1, VIntVector v2 -> 
             if List.length v1 = List.length v2 then
               env2, VIntVector (List.map2 (fun a b -> a - b) v1 v2)
             else raise (RuntimeError "Vector dimensions don't match for subtraction")
         | VFloatVector v1, VFloatVector v2 -> 
             if List.length v1 = List.length v2 then
               env2, VFloatVector (List.map2 (fun a b -> a -. b) v1 v2)
             else raise (RuntimeError "Vector dimensions don't match for subtraction")
         | VIntMatrix m1, VIntMatrix m2 -> 
             let r1 = List.length m1 in
             let r2 = List.length m2 in
             if r1 = r2 && r1 > 0 then
               let c1 = List.length (List.hd m1) in
               let c2 = List.length (List.hd m2) in
               if c1 = c2 then
                 env2, VIntMatrix (List.map2 (fun row1 row2 -> 
                   List.map2 (fun a b -> a - b) row1 row2) m1 m2)
               else raise (RuntimeError "Matrix dimensions don't match for subtraction")
             else raise (RuntimeError "Matrix dimensions don't match for subtraction")
         | VFloatMatrix m1, VFloatMatrix m2 -> 
             let r1 = List.length m1 in
             let r2 = List.length m2 in
             if r1 = r2 && r1 > 0 then
               let c1 = List.length (List.hd m1) in
               let c2 = List.length (List.hd m2) in
               if c1 = c2 then
                 env2, VFloatMatrix (List.map2 (fun row1 row2 -> 
                   List.map2 (fun a b -> a -. b) row1 row2) m1 m2)
               else raise (RuntimeError "Matrix dimensions don't match for subtraction")
             else raise (RuntimeError "Matrix dimensions don't match for subtraction")
         | _, _ -> raise (RuntimeError "Type mismatch in subtraction"))
    
    | Mul (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> env2, VInt (i1 * i2)
         | VFloat f1, VFloat f2 -> env2, VFloat (f1 *. f2)
         (* Scalar-vector multiplication *)
         | VInt n, VIntVector v -> env2, VIntVector (List.map (fun x -> n * x) v)
         | VIntVector v, VInt n -> env2, VIntVector (List.map (fun x -> x * n) v)
         | VFloat n, VFloatVector v -> env2, VFloatVector (List.map (fun x -> n *. x) v)
         | VFloatVector v, VFloat n -> env2, VFloatVector (List.map (fun x -> x *. n) v)
         (* Matrix multiplication *)
         | VIntMatrix m1, VIntMatrix m2 -> 
             let _ = List.length m1 in
             let r2 = List.length m2 in
             if r2 > 0 then
               let c1 = List.length (List.hd m1) in
               let c2 = List.length (List.hd m2) in
               if c1 = r2 then
                 (* Matrix multiplication implementation *)
                 let transpose_m2 = List.init c2 (fun j ->
                   List.init r2 (fun i -> List.nth (List.nth m2 i) j)) in
                 let result = List.map (fun row1 ->
                   List.map (fun col2 ->
                     List.fold_left2 (fun acc a b -> acc + a * b) 0 row1 col2
                   ) transpose_m2
                 ) m1 in
                 env2, VIntMatrix result
               else raise (RuntimeError "Matrix dimensions don't match for multiplication")
             else raise (RuntimeError "Cannot multiply with empty matrix")
         | VFloatMatrix m1, VFloatMatrix m2 -> 
             let _ = List.length m1 in
             let r2 = List.length m2 in
             if r2 > 0 then
               let c1 = List.length (List.hd m1) in
               let c2 = List.length (List.hd m2) in
               if c1 = r2 then
                 (* Matrix multiplication implementation *)
                 let transpose_m2 = List.init c2 (fun j ->
                   List.init r2 (fun i -> List.nth (List.nth m2 i) j)) in
                 let result = List.map (fun row1 ->
                   List.map (fun col2 ->
                     List.fold_left2 (fun acc a b -> acc +. a *. b) 0.0 row1 col2
                   ) transpose_m2
                 ) m1 in
                 env2, VFloatMatrix result
               else raise (RuntimeError "Matrix dimensions don't match for multiplication")
             else raise (RuntimeError "Cannot multiply with empty matrix")  
         (* Vector dot product *)
         | VIntVector v1, VIntVector v2 when List.length v1 = List.length v2 ->
             env2, VInt (List.fold_left2 (fun acc a b -> acc + a * b) 0 v1 v2)
         | VFloatVector v1, VFloatVector v2 when List.length v1 = List.length v2 ->
             env2, VFloat (List.fold_left2 (fun acc a b -> acc +. a *. b) 0. v1 v2)
         | _, _ -> raise (RuntimeError "Type mismatch in multiplication"))
  
    | Div (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> 
             if i2 = 0 then raise (RuntimeError "Division by zero")
             else env2, VInt (i1 / i2)
         | VFloat f1, VFloat f2 -> 
             if f2 = 0.0 then raise (RuntimeError "Division by zero")
             else env2, VFloat (f1 /. f2)
         | _, _ -> raise (RuntimeError "Type mismatch in division"))
  
    | Mod (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> 
             if i2 = 0 then raise (RuntimeError "Modulo by zero")
             else env2, VInt (i1 mod i2)
         | _, _ -> raise (RuntimeError "Type mismatch in modulo"))
  
    | Abs e ->
        let env', v = eval env e in
        (match v with
         | VInt i -> env', VInt (abs i)
         | VFloat f -> env', VFloat (abs_float f)
         | _ -> raise (RuntimeError "Type mismatch in absolute value"))
  
    (* Comparisons *)
    | Eq (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> env2, VBool (i1 = i2)
         | VFloat f1, VFloat f2 -> env2, VBool (f1 = f2)
         | VBool b1, VBool b2 -> env2, VBool (b1 = b2)
         | _, _ -> raise (RuntimeError "Type mismatch in equality comparison"))
  
    | Neq (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> env2, VBool (i1 <> i2)
         | VFloat f1, VFloat f2 -> env2, VBool (f1 <> f2)
         | VBool b1, VBool b2 -> env2, VBool (b1 <> b2)
         | _, _ -> raise (RuntimeError "Type mismatch in inequality comparison"))
  
    | Lt (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> env2, VBool (i1 < i2)
         | VFloat f1, VFloat f2 -> env2, VBool (f1 < f2)
         | _, _ -> raise (RuntimeError "Type mismatch in less-than comparison"))
  
    | Le (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> env2, VBool (i1 <= i2)
         | VFloat f1, VFloat f2 -> env2, VBool (f1 <= f2)
         | _, _ -> raise (RuntimeError "Type mismatch in less-than-or-equal comparison"))
  
    | Gt (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> env2, VBool (i1 > i2)
         | VFloat f1, VFloat f2 -> env2, VBool (f1 > f2)
         | _, _ -> raise (RuntimeError "Type mismatch in greater-than comparison"))
  
    | Ge (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VInt i1, VInt i2 -> env2, VBool (i1 >= i2)
         | VFloat f1, VFloat f2 -> env2, VBool (f1 >= f2)
         | _, _ -> raise (RuntimeError "Type mismatch in greater-than-or-equal comparison"))
  
    (* Boolean operations *)
    | And (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VBool b1, VBool b2 -> env2, VBool (b1 && b2)
         | _, _ -> raise (RuntimeError "Type mismatch in logical AND"))
  
    | Or (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VBool b1, VBool b2 -> env2, VBool (b1 || b2)
         | _, _ -> raise (RuntimeError "Type mismatch in logical OR"))
  
    | Not e ->
        let env1, v = eval env e in
        (match v with
         | VBool b -> env1, VBool (not b)
         | _ -> raise (RuntimeError "Type mismatch in logical NOT"))
  
    (* Vector/Matrix operations *)
    | Mag e ->
        let env1, v = eval env e in
        (match v with
         | VIntVector vec -> 
             let sum_squares = List.fold_left (fun acc x -> acc + x * x) 0 vec in
             env1, VFloat (sqrt (float_of_int sum_squares))
         | VFloatVector vec -> 
             let sum_squares = List.fold_left (fun acc x -> acc +. x *. x) 0.0 vec in
             env1, VFloat (sqrt sum_squares)
         | _ -> raise (RuntimeError "Magnitude operation requires a vector"))
  
    | Angle (e1, e2) ->
        let env1, v1 = eval env e1 in
        let env2, v2 = eval env1 e2 in
        (match v1, v2 with
         | VIntVector vec1, VIntVector vec2 ->
             if List.length vec1 = List.length vec2 then
               let dot_product = List.fold_left2 (fun acc a b -> acc + a * b) 0 vec1 vec2 in
               let mag1 = sqrt (float_of_int (List.fold_left (fun acc x -> acc + x * x) 0 vec1)) in
               let mag2 = sqrt (float_of_int (List.fold_left (fun acc x -> acc + x * x) 0 vec2)) in
               env2, VFloat (acos (float_of_int dot_product /. (mag1 *. mag2)))
             else raise (RuntimeError "Vector dimensions don't match for angle calculation")
         | VFloatVector vec1, VFloatVector vec2 ->
             if List.length vec1 = List.length vec2 then
               let dot_product = List.fold_left2 (fun acc a b -> acc +. a *. b) 0.0 vec1 vec2 in
               let mag1 = sqrt (List.fold_left (fun acc x -> acc +. x *. x) 0.0 vec1) in
               let mag2 = sqrt (List.fold_left (fun acc x -> acc +. x *. x) 0.0 vec2) in
               env2, VFloat (acos (dot_product /. (mag1 *. mag2)))
             else raise (RuntimeError "Vector dimensions don't match for angle calculation")
         | _, _ -> raise (RuntimeError "Angle operation requires two vectors"))
  
    | Dim e ->
        let env1, v = eval env e in
        (match v with
         | VIntVector vec -> env1, VInt (List.length vec)
         | VFloatVector vec -> env1, VInt (List.length vec)
         | VIntMatrix m when m <> [] -> env1, VInt (List.length m)  (* Returns number of rows *)
         | VFloatMatrix m when m <> [] -> env1, VInt (List.length m)
         | _ -> raise (RuntimeError "Dimension operation requires a vector or matrix"))
  
    | Trans e ->
        let env1, v = eval env e in
        (match v with
         | VIntMatrix m ->
             if m = [] then env1, VIntMatrix []
             else
               let rows = List.length m in
               let cols = List.length (List.hd m) in
               let transposed = List.init cols (fun j ->
                 List.init rows (fun i ->
                   List.nth (List.nth m i) j
                 )
               ) in
               env1, VIntMatrix transposed
         | VFloatMatrix m ->
             if m = [] then env1, VFloatMatrix []
             else
               let rows = List.length m in
               let cols = List.length (List.hd m) in
               let transposed = List.init cols (fun j ->
                 List.init rows (fun i ->
                   List.nth (List.nth m i) j
                 )
               ) in
               env1, VFloatMatrix transposed
         | _ -> raise (RuntimeError "Transpose operation requires a matrix"))
  
    | Det e ->
        let env1, v = eval env e in
        let rec determinant_int m =
          let n = List.length m in
          if n = 1 then List.hd (List.hd m)
          else if n = 2 then
            let a = List.hd (List.hd m) in
            let b = List.nth (List.hd m) 1 in
            let c = List.hd (List.nth m 1) in
            let d = List.nth (List.nth m 1) 1 in
            a * d - b * c
          else
            let first_row = List.hd m in
            List.mapi (fun j elem ->
              let factor = if j mod 2 = 0 then elem else -elem in
              let minor = List.tl m |> List.map (fun row ->
                List.mapi (fun i cell -> if i = j then None else Some cell) row
                |> List.filter_map (fun x -> x)
              ) in
              factor * determinant_int minor
            ) first_row |> List.fold_left (+) 0
        in
        
        let rec determinant_float m =
          let n = List.length m in
          if n = 1 then List.hd (List.hd m)
          else if n = 2 then
            let a = List.hd (List.hd m) in
            let b = List.nth (List.hd m) 1 in
            let c = List.hd (List.nth m 1) in
            let d = List.nth (List.nth m 1) 1 in
            a *. d -. b *. c
          else
            let first_row = List.hd m in
            List.mapi (fun j elem ->
              let factor = if j mod 2 = 0 then elem else -.elem in
              let minor = List.tl m |> List.map (fun row ->
                List.mapi (fun i cell -> if i = j then None else Some cell) row
                |> List.filter_map (fun x -> x)
              ) in
              factor *. determinant_float minor
            ) first_row |> List.fold_left (+.) 0.0
        in
        
        (match v with
         | VIntMatrix m ->
             let rows = List.length m in
             if m = [] || rows = 0 then env1, VInt 0
             else if rows <> List.length (List.hd m) then
               raise (RuntimeError "Determinant requires a square matrix")
             else env1, VInt (determinant_int m)
         | VFloatMatrix m ->
             let rows = List.length m in
             if m = [] || rows = 0 then env1, VFloat 0.0
             else if rows <> List.length (List.hd m) then
               raise (RuntimeError "Determinant requires a square matrix")
             else env1, VFloat (determinant_float m)
         | _ -> raise (RuntimeError "Determinant operation requires a matrix"))
  
    (* Variable declaration and assignment *)
    | Dec (name, _) -> 
        (* Just declare without initialization *)
        (name, VUnit):: env, VUnit
  
    | DecWithAssign (name, _, e) ->
        let env1, value = eval env e in
        (name, value) :: env1, VUnit
        
    | Assign (name, e) ->
        let env1, value = eval env e in
        update_value env1 name value, VUnit
        
    (* Control flow *)
    | Cond (cond, then_expr, else_expr) ->
        let env1, cond_val = eval env cond in
        (match cond_val with
         | VBool true -> eval env1 then_expr
         | VBool false -> eval env1 else_expr
         | _ -> raise (RuntimeError "Condition must evaluate to a boolean"))
  
    | Seq exprs ->
        (match exprs with
         | [] -> env, VUnit
         | [e] -> eval env e
         | e::es -> 
             let env1, _ = eval env e in
             eval env1 (Seq es))
             
    | ForLoop (iterator, start, end_expr, body) ->
        let env1, start_val = eval env start in
        let env2, end_val = eval env1 end_expr in
        (match start_val, end_val with
         | VInt start_int, VInt end_int ->
             let rec loop i env_loop =
               if i > end_int then env_loop, VUnit
               else
                 let loop_env = (iterator, VInt i)::env_loop in
                 let env_after, _ = eval loop_env body in
                 let env_next = List.filter (fun (n,_) -> n <> iterator) env_after in
                 loop (i+1) env_next
             in
             loop start_int env2
         | _, _ -> raise (RuntimeError "For loop bounds must evaluate to integers"))
  
    | WhileLoop (cond, body) ->
        let rec loop env_loop =
          let env_cond, cond_val = eval env_loop cond in
          match cond_val with
          | VBool true ->
              let env_after, _ = eval env_cond body in
              loop env_after
          | VBool false -> env_cond, VUnit
          | _ -> raise (RuntimeError "While condition must evaluate to a boolean")
        in
        loop env
        
    | ElementAccess (arr, idx, None) ->
        (* Vector access *)
        let env1, arr_val = eval env arr in
        let env2, idx_val = eval env1 idx in
        (match arr_val, idx_val with
         | VIntVector vec, VInt i ->
             if i < 0 || i >= List.length vec then
               raise (RuntimeError "Vector index out of bounds")
             else env2, VInt (List.nth vec i)
         | VFloatVector vec, VInt i ->
             if i < 0 || i >= List.length vec then
               raise (RuntimeError "Vector index out of bounds")
             else env2, VFloat (List.nth vec i)
         | _, _ -> raise (RuntimeError "Vector access requires a vector and integer index"))
  
    | ElementAccess (arr, row_expr, Some col_expr) ->
        (* Matrix access *)
        let env1, arr_val = eval env arr in
        let env2, row_val = eval env1 row_expr in
        let env3, col_val = eval env2 col_expr in
        (match arr_val, row_val, col_val with
         | VIntMatrix mat, VInt row, VInt col ->
             if row < 0 || row >= List.length mat then
               raise (RuntimeError "Matrix row index out of bounds")
             else
               let row_vec = List.nth mat row in
               if col < 0 || col >= List.length row_vec then
                 raise (RuntimeError "Matrix column index out of bounds")
               else env3, VInt (List.nth row_vec col)
         | VFloatMatrix mat, VInt row, VInt col ->
             if row < 0 || row >= List.length mat then
               raise (RuntimeError "Matrix row index out of bounds")
             else
               let row_vec = List.nth mat row in
               if col < 0 || col >= List.length row_vec then
                 raise (RuntimeError "Matrix column index out of bounds")
               else env3, VFloat (List.nth row_vec col)
         | _, _, _ -> raise (RuntimeError "Matrix access requires a matrix and integer indices"))
         
    (* I/O Operations *)
    | Print var ->
        let value = lookup_value env var in
        Printf.printf "%s\n" (string_of_value value);
        env, VUnit
        
    | InputStd ->
        let input = read_line () in
        (try env, VInt (int_of_string input)
        with Failure _ ->
          try env, VFloat (float_of_string input)
          with Failure _ -> env, VUnit)
  
    | InputFile filename ->
        try
          let ic = open_in filename in
          let content = really_input_string ic (in_channel_length ic) in
          close_in ic;
          try 
            env, VInt (int_of_string content)
            with _ -> 
            try 
                env, VFloat (float_of_string content)
            with _ -> 
                env, VUnit
        with _ -> raise (RuntimeError ("Could not read file: " ^ filename))

    let eval_program prog =
    let env, result = eval [] prog in
    result