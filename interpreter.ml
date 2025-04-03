open Str
open Type_checker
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

(* Helper functions for parsing different input types *)
let parse_bool str =
    match String.lowercase_ascii (String.trim str) with
    | "true" -> VBool true
    | "false" -> VBool false
    | _ -> raise (Failure "Invalid boolean value")
  
  let parse_int str =
    VInt (int_of_string (String.trim str))
  
  let parse_float str =
    VFloat (float_of_string (String.trim str))
  
  (* Helper to parse a list of integers from string like [1,2,3] *)
  let parse_int_vector str =
    let str = String.trim str in
    if not (String.length str >= 2 && str.[0] = '[' && str.[String.length str - 1] = ']') then
      raise (Failure "Invalid vector format")
    else
      let content = String.sub str 1 (String.length str - 2) in
      let elements = List.map String.trim (String.split_on_char ',' content) in
      VIntVector (List.map int_of_string elements)
  
  (* Helper to parse a list of floats from string like [1.0,2.5,3.7] *)
  let parse_float_vector str =
    let str = String.trim str in
    if not (String.length str >= 2 && str.[0] = '[' && str.[String.length str - 1] = ']') then
      raise (Failure "Invalid vector format")
    else
      let content = String.sub str 1 (String.length str - 2) in
      let elements = List.map String.trim (String.split_on_char ',' content) in
      VFloatVector (List.map float_of_string elements)
  
(* Helper to parse a matrix of integers from string like [[1,2],[3,4]] *)
let parse_int_matrix str =
  let str = String.trim str in
  if not (String.length str >= 4 && str.[0] = '[' && str.[1] = '[' && 
          str.[String.length str - 2] = ']' && str.[String.length str - 1] = ']') then
    raise (Failure "Invalid matrix format")
  else
    (* Extract content between outer brackets *)
    let content = String.sub str 2 (String.length str - 4) in
    (* Split rows using regex *)
    let rows = Str.split (Str.regexp "\\],\\[") content in
    (* Parse each row *)
    let parsed_rows = List.map (fun s -> 
      List.map int_of_string (String.split_on_char ',' s)
    ) rows in
    VIntMatrix parsed_rows

(* Helper to parse a matrix of floats from string like [[1.0,2.5],[3.7,4.2]] *)
let parse_float_matrix str =
  let str = String.trim str in
  if not (String.length str >= 4 && str.[0] = '[' && str.[1] = '[' && 
          str.[String.length str - 2] = ']' && str.[String.length str - 1] = ']') then
    raise (Failure "Invalid matrix format")
  else
    (* Extract content between outer brackets *)
    let content = String.sub str 2 (String.length str - 4) in
    (* Split rows using regex *)
    let rows = Str.split (Str.regexp "\\],\\[") content in
    (* Parse each row *)
    let parsed_rows = List.map (fun s -> 
      List.map float_of_string (String.split_on_char ',' s)
    ) rows in
    VFloatMatrix parsed_rows
  
  (* Process input based on the expected type *)
  let process_input_for_type typ input_lines =
    match typ with
    | Bool -> 
        (if List.length input_lines <> 1 then 
          raise (RuntimeError "Boolean input should be a single line")
        else
          parse_bool (List.hd input_lines))
    | Int -> 
        (if List.length input_lines <> 1 then 
          raise (RuntimeError "Integer input should be a single line")
        else
          parse_int (List.hd input_lines))
    | Float -> 
        (if List.length input_lines <> 1 then 
          raise (RuntimeError "Float input should be a single line")
        else
          parse_float (List.hd input_lines))
    | IntVector n -> 
        (if List.length input_lines <> 2 then 
          raise (RuntimeError "Vector input should be two lines: dimension and values")
        else
          let dim = int_of_string (String.trim (List.nth input_lines 0)) in
          let vector = parse_int_vector (List.nth input_lines 1) in
          (match vector with
          | VIntVector v -> 
              if List.length v <> dim then 
                raise (RuntimeError ("Vector dimension mismatch: expected " ^ 
                                    string_of_int dim ^ ", got " ^ 
                                    string_of_int (List.length v)))
              else vector
          | _ -> raise (RuntimeError "Expected integer vector")))
    | FloatVector n -> 
        (if List.length input_lines <> 2 then 
          raise (RuntimeError "Vector input should be two lines: dimension and values")
        else
          let dim = int_of_string (String.trim (List.nth input_lines 0)) in
          let vector = parse_float_vector (List.nth input_lines 1) in
          (match vector with
          | VFloatVector v -> 
              if List.length v <> dim then 
                raise (RuntimeError ("Vector dimension mismatch: expected " ^ 
                                    string_of_int dim ^ ", got " ^ 
                                    string_of_int (List.length v)))
              else vector
          | _ -> raise (RuntimeError "Expected float vector")))
    | IntMatrix (rows, cols) -> 
        (if List.length input_lines <> 2 then 
          raise (RuntimeError "Matrix input should be two lines: dimensions and values")
        else
          let dims = String.split_on_char ',' (String.trim (List.nth input_lines 0)) in
          if List.length dims <> 2 then
            raise (RuntimeError "Matrix dimensions should be specified as 'rows,cols'")
          else
            let r = int_of_string (String.trim (List.nth dims 0)) in
            let c = int_of_string (String.trim (List.nth dims 1)) in
            if r <> rows || c <> cols then
              raise (RuntimeError ("Matrix dimension mismatch: expected " ^ 
                                  string_of_int rows ^ "," ^ string_of_int cols ^ 
                                  ", got " ^ string_of_int r ^ "," ^ string_of_int c))
            else 
              let matrix = parse_int_matrix (List.nth input_lines 1) in
              matrix)
    | FloatMatrix (rows, cols) -> 
        (if List.length input_lines <> 2 then 
          raise (RuntimeError "Matrix input should be two lines: dimensions and values")
        else
          let dims = String.split_on_char ',' (String.trim (List.nth input_lines 0)) in
          if List.length dims <> 2 then
            raise (RuntimeError "Matrix dimensions should be specified as 'rows,cols'")
          else
            let r = int_of_string (String.trim (List.nth dims 0)) in
            let c = int_of_string (String.trim (List.nth dims 1)) in
            if r <> rows || c <> cols then
              raise (RuntimeError ("Matrix dimension mismatch: expected " ^ 
                                  string_of_int rows ^ "," ^ string_of_int cols ^ 
                                  ", got " ^ string_of_int r ^ "," ^ string_of_int c))
            else 
              let matrix = parse_float_matrix (List.nth input_lines 1) in
              matrix)
    | Unit -> 
        VUnit

(* Updated helper for reading vector input *)
let read_vector_input vector_type size =
  (* First line: read dimension *)
  Printf.printf "Enter vector dimension: ";
  flush stdout;
  let _ = read_line () in
  (* let dim = int_of_string (String.trim dim_input) in *)
  
  (* Validate dimension matches declared type *)
  (* if dim <> size then
    raise (RuntimeError ("Input dimension " ^ string_of_int dim ^ 
                         " doesn't match declared size " ^ string_of_int size))
  else *)
    (* Second line: read vector values *)
    Printf.printf "Enter vector values in format [v1,v2,...]: ";
    flush stdout;
    let vec_input = read_line () in
    
    (* Parse based on vector type *)
    if vector_type = "int" then
      parse_int_vector vec_input
    else
      parse_float_vector vec_input

(* Updated helper for reading matrix input *)
let read_matrix_input matrix_type rows cols =
  (* First line: read dimensions *)
  Printf.printf "Enter matrix dimensions as rows,cols: ";
  flush stdout;
  let dim_input = read_line () in
  
  (* Parse and validate dimensions *)
  let dims = String.split_on_char ',' (String.trim dim_input) in
  if List.length dims <> 2 then
    raise (RuntimeError "Matrix dimensions should be specified as 'rows,cols'")
  else
    let _ = int_of_string (String.trim (List.nth dims 0)) in
    let _ = int_of_string (String.trim (List.nth dims 1)) in
    
    (* if r <> rows || c <> cols then
      raise (RuntimeError ("Input dimensions " ^ string_of_int r ^ "," ^ string_of_int c ^ 
                           " don't match declared size " ^ string_of_int rows ^ "," ^ 
                           string_of_int cols))
    else
      Second line: read matrix values *)
      Printf.printf "Enter matrix in format [[r1c1,r1c2,...],[r2c1,r2c2,...],...]: ";
      flush stdout;
      let mat_input = read_line () in
      
      (* Parse based on matrix type *)
      if matrix_type = "int" then
        parse_int_matrix mat_input
      else
        parse_float_matrix mat_input

(* Helper to resolve file paths relative to the executable *)
(* Helper to resolve file paths with better debugging *)
(* Helper to resolve file paths with better debugging *)
let resolve_path filename =
  (* Strip quotes if present *)
  let clean_filename = 
    if String.length filename >= 2 && 
       filename.[0] = '"' && 
       filename.[String.length filename - 1] = '"' then
      String.sub filename 1 (String.length filename - 2)
    else
      filename
  in
  
  Printf.eprintf "Looking for file: %s\n" clean_filename;
  
  let try_locations = [
    clean_filename;                                              (* Current directory *)
    Filename.concat (Sys.getcwd()) clean_filename;               (* Full path to current dir *)
    Filename.concat (Filename.dirname Sys.executable_name) clean_filename; (* Executable dir *)
  ] in
  
  let rec try_find = function
    | [] -> 
        Printf.eprintf "ERROR: File not found in any location: %s\n" clean_filename;
        clean_filename  (* Return cleaned name even if not found *)
    | path :: rest ->
        Printf.eprintf "Trying path: %s\n" path;
        if Sys.file_exists path then begin
          Printf.eprintf "Found file at: %s\n" path;
          path
        end else
          try_find rest
  in
  try_find try_locations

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
        | VIntVector v1, VIntMatrix m2 when List.length v1 = List.length m2 ->
            (* v1 is treated as a row vector [a,b,c] and m2 as an n×m matrix *)
            (* Result should be a row vector with length equal to number of columns in m2 *)
            let cols = 
                if List.length m2 = 0 then 0 
                else List.length (List.hd m2)
            in
            let result = List.init cols (fun j ->
                List.fold_left2 (fun acc vi row_i ->
                acc + vi * List.nth (List.nth m2 row_i) j
                ) 0 v1 (List.init (List.length v1) (fun i -> i))
            ) in
            env2, VIntVector result
        
        | VFloatVector v1, VFloatMatrix m2 when List.length v1 = List.length m2 ->
            (* Same logic for float vectors/matrices *)
            let cols = 
                if List.length m2 = 0 then 0 
                else List.length (List.hd m2)
            in
            let result = List.init cols (fun j ->
                List.fold_left2 (fun acc vi row_i ->
                acc +. vi *. List.nth (List.nth m2 row_i) j
                ) 0.0 v1 (List.init (List.length v1) (fun i -> i))
            ) in
            env2, VFloatVector result
        | VIntMatrix m1, VIntVector v2 ->
          (* Check dimensions: # of columns in matrix must equal vector length *)
          if m1 = [] then env2, VIntVector []
          else if List.length (List.hd m1) = List.length v2 then
              (* For each row in m1, compute dot product with v2 *)
              let result = List.map (fun row ->
                  List.fold_left2 (fun acc a b -> acc + a * b) 0 row v2
              ) m1 in
              env2, VIntVector result
          else raise (RuntimeError "Matrix-vector multiplication dimension mismatch")
      
       | VFloatMatrix m1, VFloatVector v2 ->
          (* Check dimensions: # of columns in matrix must equal vector length *)
          if m1 = [] then env2, VFloatVector []
          else if List.length (List.hd m1) = List.length v2 then
              (* For each row in m1, compute dot product with v2 *)
              let result = List.map (fun row ->
                  List.fold_left2 (fun acc a b -> acc +. a *. b) 0.0 row v2
              ) m1 in
              env2, VFloatVector result
          else raise (RuntimeError "Matrix-vector multiplication dimension mismatch")
         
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
  
    | DecWithAssign (name, typ, e) ->
        (match e with
        | InputStd ->
            (* Use declared type to guide input parsing *)
            let input_value = 
              (match typ with
              | Bool -> 
                  (Printf.printf "Enter boolean value (true/false): ";
                   flush stdout;
                   parse_bool (read_line ()))
              | Int ->
                  (Printf.printf "Enter integer value: ";
                   flush stdout;
                   parse_int (read_line ()))
              | Float ->
                  (Printf.printf "Enter float value: ";
                   flush stdout;
                   parse_float (read_line ()))
              | IntVector n ->
                  read_vector_input "int" n
              | FloatVector n ->
                  read_vector_input "float" n
              | IntMatrix(rows, cols) ->
                  read_matrix_input "int" rows cols
              | FloatMatrix(rows, cols) ->
                  read_matrix_input "float" rows cols
              | Unit -> VUnit)
            in
            ((name, input_value) :: env, VUnit)
            
        | InputFile filename ->  (let resolved_filename = resolve_path filename in
            (* Use declared type to guide file parsing *)
            (let input_value =
              (try
                let ic = open_in resolved_filename in
                (* For scalar types (Bool, Int, Float), read one line *)
                (* For vectors and matrices, read two lines *)
                (match typ with
                | Bool | Int | Float ->
                    let content = input_line ic in
                    close_in ic;
                    (match typ with
                    | Bool -> parse_bool content
                    | Int -> parse_int content
                    | Float -> parse_float content
                    | _ -> assert false) (* Unreachable *)
                    
                | IntVector n ->
                    (* First line: dimension *)
                    let dim_str = input_line ic in
                    let _ = int_of_string (String.trim dim_str) in
                    (* if dim <> n then 
                      raise (RuntimeError ("Vector dimension mismatch: expected " ^ 
                                          string_of_int n ^ ", got " ^ string_of_int dim))
                    else *)
                      (* Second line: vector content *)
                      let vec_str = input_line ic in
                      close_in ic;
                      parse_int_vector vec_str
                      
                | FloatVector n ->
                    let dim_str = input_line ic in
                    let _ = int_of_string (String.trim dim_str) in
                    (* if dim <> n then 
                      raise (RuntimeError ("Vector dimension mismatch: expected " ^ 
                                          string_of_int n ^ ", got " ^ string_of_int dim))
                    else *)
                      let vec_str = input_line ic in
                      close_in ic;
                      parse_float_vector vec_str
                      
                | IntMatrix(rows, cols) ->
                    let dims_str = input_line ic in
                    let dims = String.split_on_char ',' (String.trim dims_str) in
                    if List.length dims <> 2 then
                      raise (RuntimeError "Matrix dimensions should be specified as 'rows,cols'")
                    else
                      let _ = int_of_string (String.trim (List.nth dims 0)) in
                      let _ = int_of_string (String.trim (List.nth dims 1)) in
                      (* if r <> rows || c <> cols then
                        raise (RuntimeError ("Matrix dimension mismatch: expected " ^ 
                                            string_of_int rows ^ "," ^ string_of_int cols ^ ", got " ^ 
                                            string_of_int r ^ "," ^ string_of_int c))
                      else *)
                        let mat_str = input_line ic in
                        close_in ic;
                        parse_int_matrix mat_str
                        
                | FloatMatrix(rows, cols) ->
                    let dims_str = input_line ic in
                    let dims = String.split_on_char ',' (String.trim dims_str) in
                    if List.length dims <> 2 then
                      raise (RuntimeError "Matrix dimensions should be specified as 'rows,cols'")
                    else
                      let _ = int_of_string (String.trim (List.nth dims 0)) in
                      let _ = int_of_string (String.trim (List.nth dims 1)) in
                      (* if r <> rows || c <> cols then
                        raise (RuntimeError ("Matrix dimension mismatch: expected " ^ 
                                            string_of_int rows ^ "," ^ string_of_int cols ^ ", got " ^ 
                                            string_of_int r ^ "," ^ string_of_int c))
                      else *)
                        let mat_str = input_line ic in
                        close_in ic;
                        parse_float_matrix mat_str
                        
                | Unit -> VUnit)
              with
              | End_of_file -> raise (RuntimeError "Unexpected end of file")
              | Sys_error msg -> 
                Printf.eprintf "Error details for %s:\n" resolved_filename;
                Printf.eprintf "- File exists check: %b\n" (Sys.file_exists resolved_filename);
                Printf.eprintf "- Is it readable: %b\n" (try let _ = open_in resolved_filename in true with _ -> false);
                raise (RuntimeError ("File error: " ^ msg))
              | e -> raise (RuntimeError ("Failed to parse file contents: " ^ Printexc.to_string e)))
            in
            ((name, input_value) :: env, VUnit)))
            
        | _ ->
            (* Regular case - evaluate the expression normally *)
            (let env1, value = eval env e in
            ((name, value) :: env1, VUnit)))
        
    | Assign (name, e) ->
        (* Regular case - evaluate the expression normally *)
        (let env1, value = eval env e in
        (update_value env1 name value, VUnit))
        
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
  
  (* Row extraction from matrix - modify existing case *)
  | ElementAccess (arr, idx, None) ->
    let env', arr_val = eval env arr in
    let env'', idx_val = eval env' idx in
    (match arr_val, idx_val with
     | VIntVector vec, VInt i ->
         if i < 0 || i >= List.length vec then
           raise (RuntimeError "Vector index out of bounds")
         else env'', VInt (List.nth vec i)
     | VFloatVector vec, VInt i ->
         if i < 0 || i >= List.length vec then
           raise (RuntimeError "Vector index out of bounds")
         else env'', VFloat (List.nth vec i)
     | VIntMatrix mat, VInt i ->
         (* NEW: Extract row i as vector *)
         if i < 0 || i >= List.length mat then
           raise (RuntimeError "Matrix row index out of bounds")
         else env'', VIntVector (List.nth mat i)
     | VFloatMatrix mat, VInt i ->
         (* NEW: Extract row i as vector *)
         if i < 0 || i >= List.length mat then
           raise (RuntimeError "Matrix row index out of bounds")
         else env'', VFloatVector (List.nth mat i)
     | _, _ -> raise (RuntimeError "Vector/Matrix access requires vector/matrix and integer index"))
  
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

    | ElementAssign (arr, idx, None, value_expr) ->
          (let env1, arr_val = eval env arr in
          let env2, idx_val = eval env1 idx in 
          let env3, value = eval env2 value_expr in
          (match arr_val, idx_val with
           | VIntVector vec, VInt i ->
               if i < 0 || i >= List.length vec then
                 raise (RuntimeError "Vector index out of bounds")
               else (match value with
                    | VInt new_val -> 
                        (* Create updated vector *)
                        let updated_vec = 
                          List.mapi (fun j x -> if j = i then new_val else x) vec in
                        (* Find variable name to update *)
                        (match arr with
                         | Var(name, _) -> 
                             update_value env3 name (VIntVector updated_vec), VUnit
                         | _ -> raise (RuntimeError "Left side of assignment must be a variable"))
                    | _ -> raise (RuntimeError "Type mismatch in element assignment"))
           
           | VFloatVector vec, VInt i ->
               (* Similar to IntVector case *)
               if i < 0 || i >= List.length vec then
                 raise (RuntimeError "Vector index out of bounds")
                else (match value with
                | VFloat new_val -> 
                    let updated_vec = 
                      List.mapi (fun j x -> if j = i then new_val else x) vec in
                    (match arr with
                     | Var(name, _) -> 
                         update_value env3 name (VFloatVector updated_vec), VUnit
                     | _ -> raise (RuntimeError "Left side of assignment must be a variable"))
                | _ -> raise (RuntimeError "Type mismatch in element assignment"))
          | VIntMatrix mat, VInt i ->
                  (* Assign a vector to a row in the matrix *)
                  if i < 0 || i >= List.length mat then
                    raise (RuntimeError "Matrix row index out of bounds")
                  else (match value with
                       | VIntVector row ->
                           if List.length (List.nth mat 0) <> List.length row then
                             raise (RuntimeError "Vector length doesn't match matrix width")
                           else
                             let updated_mat = 
                               List.mapi (fun j r -> if j = i then row else r) mat in
                             (match arr with
                              | Var(name, _) -> 
                                  update_value env3 name (VIntMatrix updated_mat), VUnit
                              | _ -> raise (RuntimeError "Left side of assignment must be a variable"))
                       | _ -> raise (RuntimeError "Type mismatch in matrix row assignment"))
                       
          | VFloatMatrix mat, VInt i -> 
                  (* Similar to IntMatrix case *)
                  if i < 0 || i >= List.length mat then
                    raise (RuntimeError "Matrix row index out of bounds")
                  else (match value with
                       | VFloatVector row ->
                           if List.length (List.nth mat 0) <> List.length row then
                             raise (RuntimeError "Vector length doesn't match matrix width")
                           else
                             let updated_mat = 
                               List.mapi (fun j r -> if j = i then row else r) mat in
                             (match arr with
                              | Var(name, _) -> 
                                  update_value env3 name (VFloatMatrix updated_mat), VUnit
                              | _ -> raise (RuntimeError "Left side of assignment must be a variable"))
                       | _ -> raise (RuntimeError "Type mismatch in matrix row assignment"))
                  
          | _, _ -> raise (RuntimeError "Vector/Matrix element assignment requires vector/matrix and integer index")))

    | ElementAssign (arr, row_expr, Some col_expr, value_expr) ->
            (let env1, arr_val = eval env arr in
            let env2, row_val = eval env1 row_expr in
            let env3, col_val = eval env2 col_expr in
            let env4, value = eval env3 value_expr in
            (match arr_val, row_val, col_val with
             | VIntMatrix mat, VInt row, VInt col ->
                 if row < 0 || row >= List.length mat then
                   raise (RuntimeError "Matrix row index out of bounds")
                 else if col < 0 || col >= List.length (List.nth mat 0) then
                   raise (RuntimeError "Matrix column index out of bounds")
                 else (match value with
                      | VInt new_val -> 
                          (* Create updated matrix *)
                          let updated_mat = 
                            List.mapi (fun i r -> 
                              if i = row then 
                                List.mapi (fun j x -> if j = col then new_val else x) r
                              else r) mat in
                          (* Find variable name to update *)
                          (match arr with
                           | Var(name, _) -> 
                               update_value env4 name (VIntMatrix updated_mat), VUnit
                           | _ -> raise (RuntimeError "Left side of assignment must be a variable"))
                      | _ -> raise (RuntimeError "Type mismatch in matrix element assignment"))
                      
             | VFloatMatrix mat, VInt row, VInt col ->
                  if row < 0 || row >= List.length mat then
                    raise (RuntimeError "Matrix row index out of bounds")
                  else if col < 0 || col >= List.length (List.nth mat 0) then
                    raise (RuntimeError "Matrix column index out of bounds")
                  else (match value with
                        | VFloat new_val -> 
                            (* Create updated matrix *)
                            let updated_mat = 
                              List.mapi (fun i r -> 
                                if i = row then 
                                  List.mapi (fun j x -> if j = col then new_val else x) r
                                else r) mat in
                            (* Find variable name to update *)
                            (match arr with
                            | Var(name, _) -> 
                                update_value env4 name (VFloatMatrix updated_mat), VUnit
                            | _ -> raise (RuntimeError "Left side of assignment must be a variable"))
                        | _ -> raise (RuntimeError "Type mismatch in matrix element assignment"))

             | _, _, _ -> raise (RuntimeError "Matrix element assignment requires matrix and integer indices")))
         
    (* I/O Operations *)
    | Print var ->
        let value = lookup_value env var in
        Printf.printf "%s\n" (string_of_value value);
        env, VUnit
        

    | _ -> env, VUnit

let eval_program prog =
    let env, result = eval [] prog in
    result