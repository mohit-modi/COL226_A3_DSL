open A2
open Lexing

(* Debug mode flag *)
let debug_mode = ref false

(* Improved helper to print position information with context *)
let print_position_with_context lexbuf =
  let pos = lexbuf.lex_curr_p in
  let line_num = pos.pos_lnum in
  let col_num = pos.pos_cnum - pos.pos_bol in
  let file = pos.pos_fname in
  
  (* Try to read the problematic line from the file *)
  let context = 
    try
      let ic = open_in file in
      try
        (* Skip to the problematic line *)
        for _ = 1 to line_num - 1 do
          ignore (input_line ic)
        done;
        let line = input_line ic in
        close_in ic;
        
        (* Show the line and mark the error position *)
        let prefix = Printf.sprintf "%d: " line_num in
        let pointer = String.make (String.length prefix + col_num) ' ' ^ "^" in
        Some (prefix ^ line ^ "\n" ^ pointer)
      with End_of_file ->
        close_in ic;
        None
    with _ -> None
  in
  
  (* Print position and context if available *)
  let pos_str = Printf.sprintf "%s:%d:%d" file line_num col_num in
  match context with
  | Some ctx -> Printf.sprintf "%s\n%s" pos_str ctx
  | None -> pos_str

(* Parse with improved error reporting *)
let parse_with_error lexbuf =
  try 
    Parser.program Lexer.toy lexbuf
  with
  | Parsing.Parse_error ->
      let pos = print_position_with_context lexbuf in
      Printf.fprintf stderr "Syntax error at %s\n" pos;
      (* Suggest common issues *)
      (* Printf.fprintf stderr "Common issues:\n";
      Printf.fprintf stderr "- Matrix/vector declarations need matching dimensions\n";
      Printf.fprintf stderr "- Matrices/vectors need a newline after dimensions\n";
      Printf.fprintf stderr "- Nested blocks need semicolons after each statement\n"; *)
      exit 1
  | Failure msg ->
      Printf.fprintf stderr "%s\n" msg;  (* Already formatted with line info *)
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
      Printf.sprintf "Cond(%s, %s, %s)" (print_expr e1) (print_expr e2) (print_expr e3)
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
  | Unit -> "Unit"

(* Syntax check mode *)
let check_syntax filename =
  let in_channel = open_in filename in
  let lexbuf = Lexing.from_channel in_channel in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = filename };
  
  (* Count lines and characters *)
  let line_count = ref 1 in
  let char_count = ref 0 in
  
  (* Process file character by character *)
  try
    while true do
      let c = input_char in_channel in
      incr char_count;
      Printf.printf "Line %d, Char %d: '%c'\n" !line_count !char_count c;
      if c = '\n' then begin
        incr line_count;
        char_count := 0;
      end;
    done;
    0
  with End_of_file ->
    close_in in_channel;
    Printf.printf "Finished: %d lines\n" !line_count;
    0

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

  (* Update main to include checking *)
  if Array.length Sys.argv > 1 && Sys.argv.(1) = "--check" then begin
    if Array.length Sys.argv > 2 then
      exit (check_syntax Sys.argv.(2))
    else
      Printf.fprintf stderr "Error: No input file specified for syntax check\n";
      exit 1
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