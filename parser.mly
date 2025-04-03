%{
(* Header *)
open Type_checker
open Interpreter

(* Enhanced error reporting *)
let line_number = ref 1  (* Track current line number *)
let last_token_start = ref 0  (* Track token start position *)

(* Update this function to track position when processing tokens *)
let track_position pos =
  line_number := pos.Lexing.pos_lnum;
  last_token_start := pos.Lexing.pos_cnum - pos.Lexing.pos_bol

(* Format error with position context *)
let format_error_with_position filename msg =
  try
    let ic = open_in filename in
    try
      (* Skip to the offending line *)
      for _ = 1 to !line_number - 1 do
        ignore (input_line ic)
      done;
      let line = input_line ic in
      close_in ic;
      
      (* Show the line and mark the error position *)
      let prefix = Printf.sprintf "Line %d: " !line_number in
      let pointer = String.make (String.length prefix + !last_token_start) ' ' ^ "^" in
      Printf.sprintf "%s\n%s%s\n%s\nError: %s" 
        (String.make 60 '-')
        prefix line 
        pointer
        msg
    with End_of_file ->
      close_in ic;
      Printf.sprintf "Line %d: %s" !line_number msg
  with _ -> 
    Printf.sprintf "Line %d: %s" !line_number msg

(* Variable type table *)
let var_table = Hashtbl.create 32

(* Helper function to get environment from var_table for type checking *)
let get_env_from_var_table () =
  Hashtbl.fold (fun k v acc -> (k, v) :: acc) var_table []

(* Add variable to type table *)
let add_var name typ =
  Hashtbl.add var_table name typ;
  Dec (name, typ)

(* Add variable with assignment to type table *)
let add_var_with_assign name typ expr =
  (* For Input operations, trust the declared type *)
  match expr with
  | InputFile _ | InputStd -> 
      Hashtbl.add var_table name typ;
      DecWithAssign (name, typ, expr)
  | _ ->
      (* Type check other expressions against the declared type *)
      let env = get_env_from_var_table () in
      try 
        let expr_type = type_of env expr in
        if expr_type = typ then
          (Hashtbl.add var_table name typ;
           DecWithAssign (name, typ, expr))
        else
          let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
          track_position (Parsing.symbol_start_pos ());
          raise (Failure (format_error_with_position filename 
                 ("Type mismatch in declaration of " ^ name ^ 
                 ": expected " ^ string_of_type typ ^ 
                 ", got " ^ string_of_type expr_type)))
      with Wrong (msg, _) -> 
        let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
        track_position (Parsing.symbol_start_pos ());
        raise (Failure (format_error_with_position filename 
               ("Type error in declaration of " ^ name ^ ": " ^ msg)))

let string_of_type = function
  | Int -> "Int"
  | Float -> "Float" 
  | Bool -> "Bool"
  | IntVector n -> Printf.sprintf "IntVector(%d)" n
  | FloatVector n -> Printf.sprintf "FloatVector(%d)" n
  | IntMatrix(r, c) -> Printf.sprintf "IntMatrix(%d, %d)" r c
  | FloatMatrix(r, c) -> Printf.sprintf "FloatMatrix(%d, %d)" r c
  | Unit -> "Unit"
%}


%token TYPE_INT TYPE_FLOAT TYPE_BOOL TYPE_VECTOR_INT TYPE_VECTOR_FLOAT TYPE_MATRIX_INT TYPE_MATRIX_FLOAT
%token PLUS MINUS MULTIPLY DIVIDE MODULUS ABSOLUTE EQ NEQ LT LE GT GE
%token AND OR NOT
%token ASSIGNMENT
%token <int> INTEGER
%token <float> FLOAT
%token <bool> BOOLEAN
%token <string> VARIABLE
%token <int*int list> VECTOR_INT
%token <int*float list> VECTOR_FLOAT
%token <int*int*int list list> MATRIX_INT
%token <int*int*float list list> MATRIX_FLOAT
%token ANGLE DIMENSION MAG TRANSPOSE DET
%token IF THEN ELSE
%token LBRACE RBRACE LPAREN RPAREN LBRACKET RBRACKET
%token INPUT PRINT
%token <string> FILENAME
%token FOR WHILE IN
%token SEMICOLON COMMA
%token EOF
%token <string> INVALID_TOKEN

%left COMMA
%right ASSIGNMENT
%left OR
%left AND
%left EQ NEQ 
%left LT LE GT GE
%left PLUS MINUS
%left MULTIPLY DIVIDE MODULUS
%left NOT
%right ABSOLUTE
%left ANGLE
%left MAG DIMENSION
%left TRANSPOSE DET
%nonassoc NEG
%nonassoc LOWER_THAN_ELSE
%nonassoc ELSE

%start program
%type <Type_checker.expr> program

%type <Type_checker.expr> expr
%type <Type_checker.expr> Statement
%type <Type_checker.expr> Assignment
%type <Type_checker.expr> Declarations
%type <Type_checker.expr> statement_list

%%


expr:
| BOOLEAN {if $1 then T else F}
| INTEGER {ConstI $1}
| FLOAT {ConstF $1}
| VECTOR_INT {let (_, v) = $1 in ConstIV v}
| VECTOR_FLOAT {let (_, v) = $1 in ConstFV v}
| MATRIX_INT {let (_, _, m) = $1 in ConstIM m}
| MATRIX_FLOAT {let (_, _, m) = $1 in ConstFM m}
| VARIABLE {
    try 
      let t = Hashtbl.find var_table $1 in 
      Var($1, t)
    with Not_found -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Undefined variable: " ^ $1)))
  }
| LPAREN expr RPAREN { let env = get_env_from_var_table () in try let _ = type_of env $2 in $2 with Wrong (msg, _) -> let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
                                                                                                                    track_position (Parsing.symbol_start_pos ());
                                                                                                                    raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg))) }
| expr AND expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (And($1, $3)) in
      And($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr OR expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Or($1, $3)) in 
      Or($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr PLUS expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Add($1, $3)) in 
      Add($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr MINUS expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Sub($1, $3)) in 
      Sub($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| MINUS expr %prec NEG {
    let env = get_env_from_var_table () in
    try 
      let expr_type = type_of env $2 in
      match expr_type with
      | Int -> 
        let _ = type_of env (Sub(ConstI 0, $2)) in 
        Sub(ConstI 0, $2)
      | Float ->
        let _ = type_of env (Sub(ConstF 0.0, $2)) in 
        Sub(ConstF 0.0, $2)
      | _ ->
        raise (Failure ("Negation only applies to numeric types"))
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr MULTIPLY expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Mul($1, $3)) in 
      Mul($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr DIVIDE expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Div($1, $3)) in 
      Div($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr MODULUS expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Mod($1, $3)) in 
      Mod($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| ABSOLUTE expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Abs($2)) in 
      Abs($2)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr EQ expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Eq($1, $3)) in 
      Eq($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr NEQ expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Neq($1, $3)) in 
      Neq($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr LT expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Lt($1, $3)) in 
      Lt($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr LE expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Le($1, $3)) in 
      Le($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr GT expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Gt($1, $3)) in 
      Gt($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr GE expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Ge($1, $3)) in 
      Ge($1, $3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| NOT expr {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Not($2)) in 
      Not($2)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| ANGLE LPAREN expr COMMA expr RPAREN {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Angle($3, $5)) in 
      Angle($3, $5)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| MAG LPAREN expr RPAREN {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Mag($3)) in 
      Mag($3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| DIMENSION LPAREN expr RPAREN {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Dim($3)) in 
      Dim($3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| TRANSPOSE LPAREN expr RPAREN {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Trans($3)) in 
      Trans($3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| DET LPAREN expr RPAREN {
    let env = get_env_from_var_table () in
    try 
      let _ = type_of env (Det($3)) in 
      Det($3)
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in expression: " ^ msg)))
  }
| expr LBRACKET expr RBRACKET {
    let env = get_env_from_var_table () in
    try 
      let arr_type = type_of env $1 in
      let idx_type = type_of env $3 in
      match arr_type with
      | IntVector _ | FloatVector _ | IntMatrix _ | FloatMatrix _ when idx_type = Int -> 
          ElementAccess($1, $3, None)
      | _ -> 
          let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
          track_position (Parsing.symbol_start_pos ());
          raise (Failure (format_error_with_position filename ("Invalid vector/matrix access")))
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in element access: " ^ msg)))
  }
| expr LBRACKET expr COMMA expr RBRACKET {
    let env = get_env_from_var_table () in
    try
      let matrix_type = type_of env $1 in
      let row_type = type_of env $3 in
      let col_type = type_of env $5 in
      match matrix_type, row_type, col_type with
      | (IntMatrix _, Int, Int) | (FloatMatrix _, Int, Int) -> ElementAccess($1, $3, Some $5)
      | _ -> 
          let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
          track_position (Parsing.symbol_start_pos ());
          raise (Failure (format_error_with_position filename ("Invalid matrix access")))
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in matrix access: " ^ msg)))
  }

Declarations:
| TYPE_INT VARIABLE {add_var $2 Int}
| TYPE_FLOAT VARIABLE {add_var $2 Float}
| TYPE_BOOL VARIABLE {add_var $2 Bool}
| TYPE_VECTOR_INT VARIABLE {add_var $2 (IntVector 0)}
| TYPE_VECTOR_FLOAT VARIABLE {add_var $2 (FloatVector 0)}
| TYPE_MATRIX_INT VARIABLE {add_var $2 (IntMatrix (0, 0))}
| TYPE_MATRIX_FLOAT VARIABLE {add_var $2 (FloatMatrix (0, 0))}
| TYPE_VECTOR_INT VARIABLE ASSIGNMENT expr {
    let env = get_env_from_var_table () in
    try
      let expr_type = type_of env $4 in
      match expr_type with
      | IntVector n -> add_var_with_assign $2 (IntVector n) $4
      | _ -> 
          let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
          track_position (Parsing.symbol_start_pos ());
          raise (Failure (format_error_with_position filename 
                 ("Type mismatch: expected int vector, got " ^ string_of_type expr_type)))
    with Wrong (msg, _) ->
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in vector declaration: " ^ msg)))
  }
| TYPE_VECTOR_FLOAT VARIABLE ASSIGNMENT expr {
    let env = get_env_from_var_table () in
    let expr_type = type_of env $4 in
    match expr_type with
    | FloatVector n -> add_var_with_assign $2 (FloatVector n) $4
    | _ -> 
        let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
        track_position (Parsing.symbol_start_pos ());
        raise (Failure (format_error_with_position filename ("Type mismatch: expected float vector")))
  }
| TYPE_MATRIX_INT VARIABLE ASSIGNMENT expr {
    let env = get_env_from_var_table () in
    let expr_type = type_of env $4 in
    match expr_type with
    | IntMatrix(r, c) -> add_var_with_assign $2 (IntMatrix(r, c)) $4
    | _ -> 
        let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
        track_position (Parsing.symbol_start_pos ());
        raise (Failure (format_error_with_position filename ("Type mismatch: expected int matrix")))
  }
| TYPE_MATRIX_FLOAT VARIABLE ASSIGNMENT expr {
    let env = get_env_from_var_table () in
    let expr_type = type_of env $4 in
    match expr_type with
    | FloatMatrix(r, c) -> add_var_with_assign $2 (FloatMatrix(r, c)) $4
    | _ -> 
        let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
        track_position (Parsing.symbol_start_pos ());
        raise (Failure (format_error_with_position filename ("Type mismatch: expected float matrix")))
  }
| TYPE_INT VARIABLE ASSIGNMENT expr {add_var_with_assign $2 Int $4}
| TYPE_FLOAT VARIABLE ASSIGNMENT expr {add_var_with_assign $2 Float $4}
| TYPE_BOOL VARIABLE ASSIGNMENT expr {add_var_with_assign $2 Bool $4}
| TYPE_INT VARIABLE ASSIGNMENT INPUT LPAREN RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 Int InputStd
  }
| TYPE_INT VARIABLE ASSIGNMENT INPUT LPAREN FILENAME RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 Int (InputFile $6)
  }
| TYPE_FLOAT VARIABLE ASSIGNMENT INPUT LPAREN RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 Float InputStd
  }
| TYPE_FLOAT VARIABLE ASSIGNMENT INPUT LPAREN FILENAME RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 Float (InputFile $6)
  }
| TYPE_BOOL VARIABLE ASSIGNMENT INPUT LPAREN RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 Bool InputStd
  }
| TYPE_BOOL VARIABLE ASSIGNMENT INPUT LPAREN FILENAME RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 Bool (InputFile $6)
  }
| TYPE_VECTOR_INT VARIABLE ASSIGNMENT INPUT LPAREN RPAREN {
    track_position (Parsing.symbol_start_pos ());
    (* Use a placeholder dimension that will be determined at runtime *)
    add_var_with_assign $2 (IntVector 0) InputStd
  }
| TYPE_VECTOR_INT VARIABLE ASSIGNMENT INPUT LPAREN FILENAME RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 (IntVector 0) (InputFile $6)
  }
| TYPE_VECTOR_FLOAT VARIABLE ASSIGNMENT INPUT LPAREN RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 (FloatVector 0) InputStd
  }
| TYPE_VECTOR_FLOAT VARIABLE ASSIGNMENT INPUT LPAREN FILENAME RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 (FloatVector 0) (InputFile $6)
  }
| TYPE_MATRIX_INT VARIABLE ASSIGNMENT INPUT LPAREN RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 (IntMatrix (0, 0)) InputStd
  }
| TYPE_MATRIX_INT VARIABLE ASSIGNMENT INPUT LPAREN FILENAME RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 (IntMatrix (0, 0)) (InputFile $6)
  }
| TYPE_MATRIX_FLOAT VARIABLE ASSIGNMENT INPUT LPAREN RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 (FloatMatrix (0, 0)) InputStd
  }
| TYPE_MATRIX_FLOAT VARIABLE ASSIGNMENT INPUT LPAREN FILENAME RPAREN {
    track_position (Parsing.symbol_start_pos ());
    add_var_with_assign $2 (FloatMatrix (0, 0)) (InputFile $6)
  }

Assignment:
| VARIABLE ASSIGNMENT expr {
    try 
      let var_type = Hashtbl.find var_table $1 in 
      let env = get_env_from_var_table () in
      let expr_type = type_of env $3 in
      if var_type = expr_type then 
        Assign($1, $3)
      else
        let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
        track_position (Parsing.symbol_start_pos ());
        raise (Failure (format_error_with_position filename ("Type mismatch in assignment - expected " ^ 
                        string_of_type var_type ^ " but got " ^ 
                        string_of_type expr_type)))
    with Not_found -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Assignment to undefined variable: " ^ $1)))
  }

| VARIABLE ASSIGNMENT INPUT LPAREN RPAREN {
    track_position (Parsing.symbol_start_pos ());
    try 
      let _ = Hashtbl.find var_table $1 in
      Assign($1, InputStd)
    with Not_found -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Assignment to undefined variable: " ^ $1)))
  }
| VARIABLE ASSIGNMENT INPUT LPAREN FILENAME RPAREN {
    track_position (Parsing.symbol_start_pos ());
    try 
      let _ = Hashtbl.find var_table $1 in 
      Assign($1, InputFile $5)
    with Not_found -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Assignment to undefined variable: " ^ $1)))
  }
 | expr LBRACKET expr RBRACKET ASSIGNMENT expr {
    let env = get_env_from_var_table () in
    try 
      let arr_type = type_of env $1 in
      let idx_type = type_of env $3 in
      match arr_type with
      | IntVector _ | FloatVector _ | IntMatrix _ | FloatMatrix _ when idx_type = Int -> 
          ElementAssign ($1, $3, None, $6)
      | _ -> 
          let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
          track_position (Parsing.symbol_start_pos ());
          raise (Failure (format_error_with_position filename ("Invalid vector assignment")))
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in vector assignment: " ^ msg)))
  }
  | expr LBRACKET expr COMMA expr RBRACKET ASSIGNMENT expr {
    let env = get_env_from_var_table () in
    try
      let matrix_type = type_of env $1 in
      let row_type = type_of env $3 in
      let col_type = type_of env $5 in
      match matrix_type, row_type, col_type with
      | (IntMatrix _, Int, Int) | (FloatMatrix _, Int, Int) -> 
          ElementAssign ($1, $3, Some $5, $8)
      | _ -> 
          let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
          track_position (Parsing.symbol_start_pos ());
          raise (Failure (format_error_with_position filename ("Invalid matrix assignment")))
    with Wrong (msg, _) -> 
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Type error in matrix assignment: " ^ msg)))
  }


Statement:
| PRINT LPAREN VARIABLE RPAREN {
    track_position (Parsing.symbol_start_pos ());
    try
      let _ = Hashtbl.find var_table $3 in
      Print($3)
    with Not_found ->
      let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
      track_position (Parsing.symbol_start_pos ());
      raise (Failure (format_error_with_position filename ("Cannot print undefined variable: " ^ $3)))
  }
| Declarations { $1 }
| Assignment { $1 }
| LBRACE statement_list RBRACE { $2 }
//| IF LPAREN expr RPAREN LBRACE statement_list RBRACE %prec LOWER_THAN_ELSE { Cond($3, $6, Seq([])) }
| IF LPAREN expr RPAREN LBRACE statement_list RBRACE ELSE LBRACE statement_list RBRACE { let env = get_env_from_var_table () in
                                                                                          try let _ = type_of env (Cond($3, $6, $10)) in 
                                                                                          Cond($3, $6, $10) with Wrong (msg, _) -> let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
                                                                                          track_position (Parsing.symbol_start_pos ());
                                                                                          raise (Failure (format_error_with_position filename ("Type error in if statement: " ^ msg))) }
//| IF expr THEN LBRACE statement_list RBRACE %prec LOWER_THAN_ELSE { Cond($2, $5, Seq([])) }
| IF expr THEN LBRACE statement_list RBRACE ELSE LBRACE statement_list RBRACE { 
    let env = get_env_from_var_table () in 
    try let _ = type_of env (Cond($2, $5, $9)) in 
        Cond($2, $5, $9) 
    with Wrong (msg, _) -> 
        let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
        track_position (Parsing.symbol_start_pos ());
        raise (Failure (format_error_with_position filename ("Type error in if statement: " ^ msg))) 
}
| FOR VARIABLE IN LPAREN expr COMMA expr RPAREN LBRACE statement_list RBRACE { let env = get_env_from_var_table () in 
                                                                                try let _ = type_of env (ForLoop($2, $5, $7, $10)) in 
                                                                                ForLoop($2, $5, $7, $10) with Wrong (msg, _) -> let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
                                                                                track_position (Parsing.symbol_start_pos ());
                                                                                raise (Failure (format_error_with_position filename ("Type error in for loop: " ^ msg))) }
| WHILE LPAREN expr RPAREN LBRACE statement_list RBRACE { let env = get_env_from_var_table () in 
                                                          try let _ = type_of env (WhileLoop($3, $6)) in 
                                                          WhileLoop($3, $6) with Wrong (msg, _) -> let filename = (Parsing.symbol_start_pos ()).Lexing.pos_fname in
                                                          track_position (Parsing.symbol_start_pos ());
                                                          raise (Failure (format_error_with_position filename ("Type error in while loop: " ^ msg))) }

statement_list:
| Statement SEMICOLON { $1 }
| Statement SEMICOLON statement_list {
    match $3 with
    | Seq(stmts) -> Seq($1 :: stmts)
    | stmt -> Seq([$1; stmt])
  }

program:
| Statement SEMICOLON EOF { $1 }
| Statement SEMICOLON program { 
    match $3 with
    | Seq(stmts) -> Seq($1 :: stmts)
    | stmt -> Seq([$1; stmt])
  }
| EOF { Seq([]) }  (* Add this to handle empty programs *)
%%

(*Tailer*)