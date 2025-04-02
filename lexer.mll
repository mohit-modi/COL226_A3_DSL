{
  open Parser
  open Str

  (* Debug function to print token names *)
  let print_token token =
    match token with
    | TYPE_INT -> "TYPE_INT"
    | TYPE_FLOAT -> "TYPE_FLOAT"
    | TYPE_BOOL -> "TYPE_BOOL"
    | TYPE_VECTOR_INT -> "TYPE_VECTOR_INT"
    | TYPE_VECTOR_FLOAT -> "TYPE_VECTOR_FLOAT"
    | TYPE_MATRIX_INT -> "TYPE_MATRIX_INT"
    | TYPE_MATRIX_FLOAT -> "TYPE_MATRIX_FLOAT"
    | PLUS -> "PLUS"
    | MINUS -> "MINUS"
    | MULTIPLY -> "MULTIPLY"
    | DIVIDE -> "DIVIDE"
    | MODULUS -> "MODULUS"
    | ABSOLUTE -> "ABSOLUTE"
    | EQ -> "EQ"
    | NEQ -> "NEQ"
    | LT -> "LT"
    | LE -> "LE"
    | GT -> "GT"
    | GE -> "GE"
    | AND -> "AND"
    | OR -> "OR"
    | NOT -> "NOT"
    | ASSIGNMENT -> "ASSIGNMENT"
    | INPUT -> "INPUT"
    | PRINT -> "PRINT"
    | IF -> "IF"
    | THEN -> "THEN"
    | ELSE -> "ELSE"
    | FOR -> "FOR"
    | WHILE -> "WHILE"
    | IN -> "IN"
    | LPAREN -> "LPAREN"
    | RPAREN -> "RPAREN"
    | LBRACE -> "LBRACE"
    | RBRACE -> "RBRACE"
    | LBRACKET -> "LBRACKET"
    | RBRACKET -> "RBRACKET"
    | SEMICOLON -> "SEMICOLON"
    | COMMA -> "COMMA"
    | EOF -> "EOF"
    | INTEGER(i) -> "INTEGER(" ^ string_of_int i ^ ")"
    | FLOAT(f) -> "FLOAT(" ^ string_of_float f ^ ")"
    | BOOLEAN(b) -> "BOOLEAN(" ^ string_of_bool b ^ ")"
    | VARIABLE(s) -> "VARIABLE(" ^ s ^ ")"
    | FILENAME(s) -> "FILENAME(" ^ s ^ ")"
    | INVALID_TOKEN(s) -> "INVALID_TOKEN(" ^ s ^ ")"
    | VECTOR_INT (n, v) -> "VECTOR_INT(" ^ string_of_int n ^ ", [" ^ String.concat ", " (List.map string_of_int v) ^ "])"
    | VECTOR_FLOAT (n, v) -> "VECTOR_FLOAT(" ^ string_of_int n ^ ", [" ^ String.concat ", " (List.map string_of_float v) ^ "])"
    | MATRIX_INT (m, n, mat) -> "MATRIX_INT(" ^ string_of_int m ^ ", " ^ string_of_int n ^ ", [[" ^ String.concat "], [" (List.map (fun row -> String.concat ", " (List.map string_of_int row)) mat) ^ "]])"
    | MATRIX_FLOAT (m, n, mat) -> "MATRIX_FLOAT(" ^ string_of_int m ^ ", " ^ string_of_int n ^ ", [[" ^ String.concat "], [" (List.map (fun row -> String.concat ", " (List.map string_of_float row)) mat) ^ "]])"
    | ANGLE -> "ANGLE"
    | DIMENSION -> "DIMENSION"
    | MAG -> "MAG"
    | TRANSPOSE -> "TRANSPOSE"
    | DET -> "DET" 
    (* | _ -> "UNKNOWN_TOKEN" *)

  (* Helper functions for parsing vectors and matrices *)
  let parse_vector_int str =
    let content = String.sub str 1 (String.length str - 2) in
    let elements = String.split_on_char ',' content in
    List.map int_of_string elements

  let parse_vector_float str =
    let content = String.sub str 1 (String.length str - 2) in
    let elements = String.split_on_char ',' content in
    List.map float_of_string elements
      
  let parse_matrix_int str =
    let content = String.sub str 2 (String.length str - 4) in
    let rows = Str.split (Str.regexp "\\],\\[") content in
    List.map (fun s -> List.map int_of_string (String.split_on_char ',' s)) rows

  let parse_matrix_float str =
    let content = String.sub str 2 (String.length str - 4) in
    let rows = Str.split (Str.regexp "\\],\\[") content in
    List.map (fun s -> List.map float_of_string (String.split_on_char ',' s)) rows

  (* Error reporting *)
  let report_error lexbuf msg =
    let pos = lexbuf.Lexing.lex_curr_p in
    Printf.sprintf "Error at line %d, position %d: %s" 
      pos.Lexing.pos_lnum 
      (pos.Lexing.pos_cnum - pos.Lexing.pos_bol) 
      msg

  (* Debug state *)
  let debug = ref false
}

let whitespace = [' ' '\t' '\r']
let newline = '\n'
let digit = ['0'-'9']
let integer = ['+''-']? digit+
let float = ['+''-']? digit+ '.' digit* | ['+''-']? digit+ ('e'|'E') ['+''-']? digit+
let letter = ['a'-'z' 'A'-'Z']
let identifier = (letter|'_') (letter|digit|'_'|'\'')*
let filename = (letter|digit|'_'|'-'|'.')+

rule toy = parse
  (* Whitespace and comments *)
  | whitespace     { toy lexbuf }
  | newline        { Lexing.new_line lexbuf; toy lexbuf }
  | "//" [^ '\n']* newline   { Lexing.new_line lexbuf; toy lexbuf }
  | "/*" ([^ '*'] | ('*' [^ '/']))* "*/"   { toy lexbuf }
  
  (* Keywords *)
  | "int"          { TYPE_INT }
  | "float"        { TYPE_FLOAT }
  | "bool"         { TYPE_BOOL }
  | "vector_int"   { TYPE_VECTOR_INT }
  | "vector_float" { TYPE_VECTOR_FLOAT }
  | "matrix_int"   { TYPE_MATRIX_INT }
  | "matrix_float" { TYPE_MATRIX_FLOAT }
  
  (* Control structures *)
  | "if"           { IF }
  | "then"         { THEN }
  | "else"         { ELSE }
  | "for"          { FOR }
  | "while"        { WHILE }
  | "in"           { IN }
  
  (* Boolean constants *)
  | "true"         { BOOLEAN(true) }
  | "false"        { BOOLEAN(false) }
  
  (* Special functions *)
  | "Input"        { INPUT }
  | "Print"        { PRINT }
  | "Abs"          { ABSOLUTE }
  | "Angle"        { ANGLE }
  | "Mag"          { MAG }
  | "Dim"          { DIMENSION }
  | "Transpose"    { TRANSPOSE }
  | "Det"          { DET }
  
  (* Operators *)
  | '+'            { PLUS }
  | '-'            { MINUS }
  | '*'            { MULTIPLY }
  | '/'            { DIVIDE }
  | '%'            { MODULUS }
  | "=="           { EQ }
  | "!="           { NEQ }
  | "<"            { LT }
  | "<="           { LE }
  | ">"            { GT }
  | ">="           { GE }
  | "&&"           { AND }
  | "||"           { OR }
  | "!"            { NOT }
  | ":="           { ASSIGNMENT }
  
  (* Delimiters *)
  | '('            { LPAREN }
  | ')'            { RPAREN }
  | '{'            { LBRACE }
  | '}'            { RBRACE }
  | '['            { LBRACKET }
  | ']'            { RBRACKET }
  | ';'            { SEMICOLON }
  | ','            { COMMA }
  
  (* Vector and matrix syntax with dimension indicators *)
  | (integer as n) '\n' ("["integer (','integer)*"]" as vec_int) {
      (* Update line position for the newline after dimension *)
      Lexing.new_line lexbuf;
      
      (* Count any additional newlines in the vector content *)
      let content = vec_int in
      let newlines = ref 0 in
      String.iter (fun c -> if c = '\n' then incr newlines) content;
      for _ = 1 to !newlines do
        Lexing.new_line lexbuf
      done;
      
      VECTOR_INT (int_of_string n, parse_vector_int vec_int)
    }
  | (integer as n) '\n' ("["float (','float)*"]" as vec_float) {
      (* Update line position for the newline after dimension *)
      Lexing.new_line lexbuf;
      
      (* Count any additional newlines in the vector content *)
      let content = vec_float in
      let newlines = ref 0 in
      String.iter (fun c -> if c = '\n' then incr newlines) content;
      for _ = 1 to !newlines do
        Lexing.new_line lexbuf
      done;
      
      VECTOR_FLOAT (int_of_string n, parse_vector_float vec_float)
    }
  | (integer as m)','(integer as n) '\n' ("[" "["integer (','integer)*"]" (','"["integer (','integer)*"]")* "]" as mat_int) {
      (* Update line position for the newline after dimensions *)
      Lexing.new_line lexbuf;
      
      (* Track line count for the matrix content *)
      let content = mat_int in
      let newlines = ref 0 in
      String.iter (fun c -> if c = '\n' then incr newlines) content;
      for _ = 1 to !newlines do
        Lexing.new_line lexbuf
      done;
      
      MATRIX_INT (int_of_string m, int_of_string n, parse_matrix_int mat_int)
    }
  | (integer as m)','(integer as n) '\n' ("[" "["float (','float)*"]" (','"["float (','float)*"]")* "]" as mat_float) {
      (* Update line position for the newline after dimensions *)
      Lexing.new_line lexbuf;
      
      (* Track line count for the matrix content *)
      let content = mat_float in
      let newlines = ref 0 in
      String.iter (fun c -> if c = '\n' then incr newlines) content;
      for _ = 1 to !newlines do
        Lexing.new_line lexbuf
      done;
      
      MATRIX_FLOAT (int_of_string m, int_of_string n, parse_matrix_float mat_float)
    }
  
  (* Constants *)
  | integer as n   { 
      INTEGER(int_of_string n) 
    }
  | float as f     { 
      FLOAT(float_of_string f) 
    }
  
  
  
  (* File names *)
  | '"' filename '"' as f {
      FILENAME(f)
    }

  (* Variable names *)
  | identifier as id { 
      VARIABLE(id) 
    }
  
  (* End of file *)
  | eof            { EOF }
  
  (* Error handling *)
  | ['0'-'9']+ ['a'-'z' 'A'-'Z' '_' ''''-']+ as invalid {
      (* INVALID_TOKEN(invalid)  *) raise (Failure (report_error lexbuf ("Invalid token: " ^ invalid)))
    }
  | _ as c         { 
      (* INVALID_TOKEN(String.make 1 c)  *) raise (Failure (report_error lexbuf ("Invalid character: " ^ String.make 1 c)))
    }

{
  (* Debug functions *)
  let set_debug flag = debug := flag
  
  let debug_lex filename =
    let in_channel = open_in filename in
    let lexbuf = Lexing.from_channel in_channel in
    debug := true;
    try
      Printf.printf "=== Lexing file: %s ===\n" filename;
      let rec process () =
        let token = toy lexbuf in
        Printf.printf "%s\n" (print_token token);
        if token = EOF then () else process ()
      in
      process ();
      close_in in_channel;
      Printf.printf "=== Lexing completed ===\n";
    with e ->
      close_in in_channel;
      Printf.printf "Lexing error: %s\n" (Printexc.to_string e);
      raise e
}