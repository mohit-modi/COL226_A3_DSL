# Makefile for Vector-Matrix DSL

# Compiler and tools
OCAMLCFLAGS = -I +str
OCAMLC = ocamlc $(OCAMLCFLAGS)
OCAMLYACC = ocamlyacc
OCAMLLEX = ocamllex

# Libraries
LIBS = str.cma

# Output executable
TARGET = main.byte

# Default target
all: $(TARGET)

# Build executable
$(TARGET): type_checker.cmo interpreter.cmo parser.cmo lexer.cmo main.cmo
	$(OCAMLC) -o $(TARGET) $(LIBS) type_checker.cmo interpreter.cmo parser.cmo lexer.cmo main.cmo

# Generate parser files
parser.mli parser.ml: parser.mly
	$(OCAMLYACC) -v parser.mly

# Generate lexer file
lexer.ml: lexer.mll
	$(OCAMLLEX) lexer.mll

# Compile individual modules
type_checker.cmo: type_checker.ml
	$(OCAMLC) -c type_checker.ml

interpreter.cmo: interpreter.ml type_checker.cmo
	$(OCAMLC) -c interpreter.ml

parser.cmi: parser.mli type_checker.cmo
	$(OCAMLC) -c parser.mli

parser.cmo: parser.ml parser.cmi interpreter.cmo
	$(OCAMLC) -c parser.ml

lexer.cmo: lexer.ml parser.cmi
	$(OCAMLC) -c lexer.ml

main.cmo: main.ml type_checker.cmo interpreter.cmo parser.cmi
	$(OCAMLC) -c main.ml

# Generate tokens and save to token.txt
token: $(TARGET)
	./$(TARGET) --debug input.txt > token.txt

# Parse the input and save AST to output.txt
ast: $(TARGET)
	./$(TARGET) input.txt > output.txt

# Run both token and AST generation
run: token ast

# Clean up
clean:
	rm -f *.cmo *.cmi *.mli parser.ml lexer.ml $(TARGET) *.output *.conflicts

# Build dependencies explicitly
.PHONY: all clean token ast run