# Makefile for Vector-Matrix DSL

# Compiler and tools
OCAMLCFLAGS = -I +str -I +unix
OCAMLC = ocamlc $(OCAMLCFLAGS)
OCAMLYACC = ocamlyacc
OCAMLLEX = ocamllex

# Libraries
LIBS = str.cma unix.cma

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

# Additional rules for separate outputs
ast: $(TARGET)
	./$(TARGET) --ast-only --ast-file ast.txt input.txt

out: $(TARGET)
	./$(TARGET) --exec-only --exec-file output.txt input.txt

run: $(TARGET)
	./$(TARGET) --ast-file ast.txt --exec-file output.txt input.txt

# Clean up
clean:
	rm -f *.cmo *.cmi *.mli parser.ml lexer.ml $(TARGET) *.output *.conflicts ast.txt token.txt output.txt

# Build dependencies explicitly
.PHONY: all clean token ast run