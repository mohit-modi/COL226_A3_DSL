open Type_checker
open Interpreter
open Lexing

(* Debug mode flag *)
let debug_mode = ref false

(* Add these new flags at the top of main.ml after debug_mode *)
let ast_output_file = ref "ast_output.txt"
let exec_output_file = ref "program_output.txt"
let ast_only = ref false
let execution_only = ref false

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
  | ElementAssign (arr, idx, None, expr) -> 
      Printf.sprintf "VectorElemAssign(%s, %s, %s)" 
        (print_expr arr) (print_expr idx) (print_expr expr)
  | ElementAssign (arr, row, Some col, expr) -> 
      Printf.sprintf "MatrixElemAssign(%s, %s, %s, %s)" 
        (print_expr arr) (print_expr row) (print_expr col) (print_expr expr)

(* Print the AST with proper indentation *)
let rec print_expr_indented expr indent =
  let indent_str = String.make (indent * 2) ' ' in
  match expr with
  | T -> indent_str ^ "true"
  | F -> indent_str ^ "false"
  | ConstI i -> indent_str ^ string_of_int i
  | ConstF f -> indent_str ^ string_of_float f
  | ConstIV v -> 
      indent_str ^ "ConstIV([\n" ^ 
      indent_str ^ "  " ^ String.concat ",\n  " (List.map string_of_int v) ^ 
      "\n" ^ indent_str ^ "])"
  | ConstFV v -> 
      indent_str ^ "ConstFV([\n" ^ 
      indent_str ^ "  " ^ String.concat ",\n  " (List.map string_of_float v) ^ 
      "\n" ^ indent_str ^ "])"
  | ConstIM m -> 
      indent_str ^ "ConstIM([\n" ^ 
      String.concat ",\n" (List.map (fun row -> 
        indent_str ^ "  [" ^ String.concat ", " (List.map string_of_int row) ^ "]") m) ^ 
      "\n" ^ indent_str ^ "])"
  | ConstFM m -> 
      indent_str ^ "ConstFM([\n" ^ 
      String.concat ",\n" (List.map (fun row -> 
        indent_str ^ "  [" ^ String.concat ", " (List.map string_of_float row) ^ "]") m) ^ 
      "\n" ^ indent_str ^ "])"
  | Var (name, typ) -> indent_str ^ "Var(" ^ name ^ ": " ^ string_of_type typ ^ ")"
  | Add (e1, e2) -> 
      indent_str ^ "Add(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Sub (e1, e2) -> 
      indent_str ^ "Sub(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Mul (e1, e2) -> 
      indent_str ^ "Mul(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Div (e1, e2) -> 
      indent_str ^ "Div(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Mod (e1, e2) -> 
      indent_str ^ "Mod(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Abs e -> 
      indent_str ^ "Abs(\n" ^ 
      print_expr_indented e (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Eq (e1, e2) -> 
      indent_str ^ "Eq(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Neq (e1, e2) -> 
      indent_str ^ "Neq(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Lt (e1, e2) -> 
      indent_str ^ "Lt(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Le (e1, e2) -> 
      indent_str ^ "Le(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Gt (e1, e2) -> 
      indent_str ^ "Gt(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Ge (e1, e2) -> 
      indent_str ^ "Ge(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | And (e1, e2) -> 
      indent_str ^ "And(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Or (e1, e2) -> 
      indent_str ^ "Or(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Not e -> 
      indent_str ^ "Not(\n" ^ 
      print_expr_indented e (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Angle (e1, e2) -> 
      indent_str ^ "Angle(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Mag e -> 
      indent_str ^ "Magnitude(\n" ^ 
      print_expr_indented e (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Dim e -> 
      indent_str ^ "Dimension(\n" ^ 
      print_expr_indented e (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Trans e -> 
      indent_str ^ "Transpose(\n" ^ 
      print_expr_indented e (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Det e -> 
      indent_str ^ "Determinant(\n" ^ 
      print_expr_indented e (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Dec (name, typ) -> 
      indent_str ^ "Dec(" ^ name ^ ": " ^ string_of_type typ ^ ")"
  | DecWithAssign (name, typ, e) -> 
      indent_str ^ "DecWithAssign(" ^ name ^ ": " ^ string_of_type typ ^ ",\n" ^ 
      print_expr_indented e (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Assign (name, e) -> 
      indent_str ^ "Assign(" ^ name ^ ",\n" ^ 
      print_expr_indented e (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Cond (e1, e2, e3) -> 
      indent_str ^ "Cond(\n" ^ 
      print_expr_indented e1 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e2 (indent + 1) ^ ",\n" ^ 
      print_expr_indented e3 (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | ForLoop (var, start, end_expr, body) -> 
      indent_str ^ "For(" ^ var ^ ",\n" ^ 
      print_expr_indented start (indent + 1) ^ ",\n" ^ 
      print_expr_indented end_expr (indent + 1) ^ ",\n" ^ 
      print_expr_indented body (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | WhileLoop (cond, body) -> 
      indent_str ^ "While(\n" ^ 
      print_expr_indented cond (indent + 1) ^ ",\n" ^ 
      print_expr_indented body (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | Seq exprs -> 
      if List.length exprs = 0 then
        indent_str ^ "Seq([])"
      else
        indent_str ^ "Seq(\n" ^ 
        String.concat ",\n" (List.map (fun e -> print_expr_indented e (indent + 1)) exprs) ^ 
        "\n" ^ indent_str ^ ")"
  | Print var -> indent_str ^ "Print(" ^ var ^ ")"
  | InputStd -> indent_str ^ "InputStd"
  | InputFile fname -> indent_str ^ "InputFile(" ^ fname ^ ")"
  | ElementAccess (arr, idx, None) -> 
      indent_str ^ "VectorAccess(\n" ^ 
      print_expr_indented arr (indent + 1) ^ ",\n" ^ 
      print_expr_indented idx (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | ElementAccess (arr, row, Some col) -> 
      indent_str ^ "MatrixAccess(\n" ^ 
      print_expr_indented arr (indent + 1) ^ ",\n" ^ 
      print_expr_indented row (indent + 1) ^ ",\n" ^ 
      print_expr_indented col (indent + 1) ^ "\n" ^ 
      indent_str ^ ")"
  | ElementAssign (arr, idx, None, expr) -> 
      indent_str ^ "VectorElemAssign(\n" ^ 
      print_expr_indented arr (indent + 1) ^ ",\n" ^
      print_expr_indented idx (indent + 1) ^ ",\n" ^
      print_expr_indented expr (indent + 1) ^ "\n" ^
      indent_str ^ ")"
  | ElementAssign (arr, row, Some col, expr) -> 
      indent_str ^ "MatrixElemAssign(\n" ^ 
      print_expr_indented arr (indent + 1) ^ ",\n" ^
      print_expr_indented row (indent + 1) ^ ",\n" ^
      print_expr_indented col (indent + 1) ^ ",\n" ^
      print_expr_indented expr (indent + 1) ^ "\n" ^
      indent_str ^ ")"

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
  (* Process command line arguments *)
  let arg_spec = [
    ("--debug", Arg.Set debug_mode, "Enable debug mode");
    ("--ast-only", Arg.Set ast_only, "Only generate AST output, no execution");
    ("--exec-only", Arg.Set execution_only, "Only execute program, no AST output");
    ("--ast-file", Arg.Set_string ast_output_file, "Output file for AST (default: ast_output.txt)");
    ("--exec-file", Arg.Set_string exec_output_file, "Output file for execution (default: program_output.txt)");
  ] in
  let usage_msg = "Usage: ./main.byte [options] <input_file>\nOptions:" in
  let input_file = ref "" in
  let anon_fun filename = input_file := filename in
  Arg.parse arg_spec anon_fun usage_msg;
  
  (* Use the default behavior if no input file specified *)
  if !input_file = "" && Array.length Sys.argv > 1 then
    input_file := Sys.argv.(Array.length Sys.argv - 1);
    
  (* Rest of the argument processing *)
  if !debug_mode && !input_file <> "" then begin
    Lexer.debug_lex(!input_file);
    exit 0
  end;

  (* Process input file *)
  let in_channel =
    if !input_file <> "" then
      try open_in !input_file
      with Sys_error msg ->
        Printf.fprintf stderr "Cannot open file %s: %s\n" !input_file msg;
        exit 1
    else
      stdin
  in
  
  let lexbuf = Lexing.from_channel in_channel in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with 
    pos_fname = if !input_file <> "" then !input_file else "stdin" };
  
  try
    let ast = parse_with_error lexbuf in
    Printf.printf "Successfully parsed and type-checked the program.\n";
    
    (* Output AST if requested *)
    if not !execution_only then begin
      (* Open AST output file *)
      let ast_oc = open_out !ast_output_file in
      
      (* Write AST to the file *)
      Printf.fprintf ast_oc "--- Abstract Syntax Tree ---\n";
      Printf.fprintf ast_oc "AST: %s\n" (print_expr ast);
      Printf.fprintf ast_oc "Indented AST:\n%s\n" (print_expr_indented ast 0);
      
      close_out ast_oc;
      Printf.printf "AST output written to %s\n" !ast_output_file;
    end;
    
    (* Execute the program if requested *)
    if not !ast_only then begin
      Printf.printf "Evaluating program...\n";
      
      (* Redirect stdout to capture program output *)
      let original_stdout = Unix.dup Unix.stdout in
      let exec_oc = open_out !exec_output_file in
      Unix.dup2 (Unix.descr_of_out_channel exec_oc) Unix.stdout;
      
      try
        let result = Interpreter.eval_program ast in
        
        (* Restore stdout *)
        flush stdout;
        Unix.dup2 original_stdout Unix.stdout;
        close_out exec_oc;
        
        Printf.printf "Program execution completed successfully.\n";
        Printf.printf "Execution output written to %s\n" !exec_output_file;
        
        if result <> Interpreter.VUnit then
          Printf.printf "Final result: %s\n" (Interpreter.string_of_value result);
      with
      | Interpreter.RuntimeError msg ->
        (* Restore stdout in case of error *)
        Unix.dup2 original_stdout Unix.stdout;
        close_out exec_oc;
        Printf.fprintf stderr "Runtime error: %s\n" msg;
        exit 1
    end;
    ast
  with e ->
    close_in in_channel;
    raise e

(* Entry point - replace current let () = ... *)
let () =
  ignore (main ())