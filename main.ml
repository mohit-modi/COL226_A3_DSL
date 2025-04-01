open A2
open Lexing

(* Debug mode flag *)
let debug_mode = ref false

(* Helper to print position information *)
let print_position lexbuf =
  let pos = lexbuf.lex_curr_p in
  let file = pos.pos_fname in
  let line = pos.pos_lnum in
  let column = pos.pos_cnum - pos.pos_bol in
  Printf.sprintf "%s:%d:%d" file line column

(* Parse with error reporting *)
let parse_with_error lexbuf =
  try 
    Parser.program Lexer.toy lexbuf
  with
  | Parsing.Parse_error ->
      let pos = print_position lexbuf in
      Printf.fprintf stderr "Syntax error at %s\n" pos;
      exit 1
  | Failure msg ->
      Printf.fprintf stderr "Error: %s\n" msg;
      exit 1

(* Print the AST - complete implementation *)
let rec print_expr = function
  | T -> "true"
  | F -> "false"
  | ConstI i -> string_of_int i
  | ConstF f -> string_of_float f
  | ConstIV v -> Printf.sprintf "ConstIV([%s])" (String.concat ", " (List.map string_of_int v))
  | ConstFV v -> Printf.sprintf "ConstFV([%s])" (String.concat ", " (List.map string_of_float v))
  | ConstIM m -> Printf.sprintf "ConstIM([%s])" 
      (String.concat "; " (List.map (fun row -> "[" ^ String.concat ", " (List.map string_of_int row) ^ "]") m))
  | ConstFM m -> Printf.sprintf "ConstFM([%s])" 
      (String.concat "; " (List.map (fun row -> "[" ^ String.concat ", " (List.map string_of_float row) ^ "]") m))
  | Var (name, typ) -> Printf.sprintf "Var(%s: %s)" name (string_of_type typ)
  | Add (e1, e2) -> Printf.sprintf "Add(%s, %s)" (print_expr e1) (print_expr e2)
  | Sub (e1, e2) -> Printf.sprintf "Sub(%s, %s)" (print_expr e1) (print_expr e2)
  | Mul (e1, e2) -> Printf.sprintf "Mul(%s, %s)" (print_expr e1) (print_expr e2)
  | Div (e1, e2) -> Printf.sprintf "Div(%s, %s)" (print_expr e1) (print_expr e2)
  | Mod (e1, e2) -> Printf.sprintf "Mod(%s, %s)" (print_expr e1) (print_expr e2)
  | Abs e -> Printf.sprintf "Abs(%s)" (print_expr e)
  | Eq (e1, e2) -> Printf.sprintf "Eq(%s, %s)" (print_expr e1) (print_expr e2)
  | Neq (e1, e2) -> Printf.sprintf "Neq(%s, %s)" (print_expr e1) (print_expr e2)
  | Lt (e1, e2) -> Printf.sprintf "Lt(%s, %s)" (print_expr e1) (print_expr e2)
  | Le (e1, e2) -> Printf.sprintf "Le(%s, %s)" (print_expr e1) (print_expr e2)
  | Gt (e1, e2) -> Printf.sprintf "Gt(%s, %s)" (print_expr e1) (print_expr e2)
  | Ge (e1, e2) -> Printf.sprintf "Ge(%s, %s)" (print_expr e1) (print_expr e2)
  | And (e1, e2) -> Printf.sprintf "And(%s, %s)" (print_expr e1) (print_expr e2)
  | Or (e1, e2) -> Printf.sprintf "Or(%s, %s)" (print_expr e1) (print_expr e2)
  | Not e -> Printf.sprintf "Not(%s)" (print_expr e)
  | Angle (e1, e2) -> Printf.sprintf "Angle(%s, %s)" (print_expr e1) (print_expr e2)
  | Mag e -> Printf.sprintf "Magnitude(%s)" (print_expr e)
  | Dim e -> Printf.sprintf "Dimension(%s)" (print_expr e)
  | Trans e -> Printf.sprintf "Transpose(%s)" (print_expr e)
  | Det e -> Printf.sprintf "Determinant(%s)" (print_expr e)
  | Dec (name, typ) -> Printf.sprintf "Dec(%s: %s)" name (string_of_type typ)
  | DecWithAssign (name, typ, e) -> 
      Printf.sprintf "DecWithAssign(%s: %s, %s)" name (string_of_type typ) (print_expr e)
  | Assign (name, e) -> Printf.sprintf "Assign(%s, %s)" name (print_expr e)
  | Cond (e1, e2, e3) -> 
      Printf.sprintf "If(%s, %s, %s)" (print_expr e1) (print_expr e2) (print_expr e3)
  | ForLoop (var, start, end_expr, body) -> 
      Printf.sprintf "For(%s, %s, %s, %s)" var (print_expr start) (print_expr end_expr) (print_expr body)
  | WhileLoop (cond, body) -> 
      Printf.sprintf "While(%s, %s)" (print_expr cond) (print_expr body)
  | Seq exprs -> 
      Printf.sprintf "Seq(%s)" (String.concat ", " (List.map print_expr exprs))
  | Print var -> Printf.sprintf "Print(%s)" var
  | InputStd -> "InputStd"
  | InputFile fname -> Printf.sprintf "InputFile(%s)" fname
  | ElementAccess (arr, idx, None) -> 
      Printf.sprintf "VectorAccess(%s, %s)" (print_expr arr) (print_expr idx)
  | ElementAccess (arr, row, Some col) -> 
      Printf.sprintf "MatrixAccess(%s, %s, %s)" (print_expr arr) (print_expr row) (print_expr col)

(* String representation of types *)
and string_of_type = function
  | Int -> "Int"
  | Float -> "Float" 
  | Bool -> "Bool"
  | IntVector n -> Printf.sprintf "IntVector(%d)" n
  | FloatVector n -> Printf.sprintf "FloatVector(%d)" n
  | IntMatrix(r, c) -> Printf.sprintf "IntMatrix(%d, %d)" r c
  | FloatMatrix(r, c) -> Printf.sprintf "FloatMatrix(%d, %d)" r c

(* Main function *)
let main () =
  (* Check for debug flag *)
  if Array.length Sys.argv > 1 && Sys.argv.(1) = "--debug" then begin
    debug_mode := true;
    if Array.length Sys.argv > 2 then
      Lexer.debug_lex(Sys.argv.(2))
    else
      Printf.fprintf stderr "Error: No input file specified for debug mode\n";
    exit 0
  end;

  (* Process input file *)
  let in_channel =
    if Array.length Sys.argv > 1 then
      let filename = Sys.argv.(1) in
      try open_in filename
      with Sys_error msg ->
        Printf.fprintf stderr "Cannot open file %s: %s\n" filename msg;
        exit 1
    else
      stdin
  in
  
  let lexbuf = Lexing.from_channel in_channel in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with 
    pos_fname = if Array.length Sys.argv > 1 then Sys.argv.(1) else "stdin" };
  
  try
    let ast = parse_with_error lexbuf in
    Printf.printf "Successfully parsed and type-checked the program.\n";
    Printf.printf "AST: %s\n" (print_expr ast);
    ast
  with e ->
    close_in in_channel;
    raise e

let () = ignore (main ())