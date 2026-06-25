# Compiler and tools
OCAMLC = ocamlc
OCAMLLEX = ocamllex
OCAMLYACC = ocamlyacc

# Source files
ML_SOURCES = ast.ml typecheck.ml parser.ml vm.ml interpreter.ml test.ml
MLI_SOURCES = parser.mli

# Object files
CMO_OBJECTS = $(ML_SOURCES:.ml=.cmo)
CMI_OBJECTS = $(ML_SOURCES:.ml=.cmi) $(MLI_SOURCES:.mli=.cmi)

# Executable name
EXEC = out

# Default target
all: $(EXEC)

# Build the executable
$(EXEC): $(CMO_OBJECTS)
	$(OCAMLC) -o $(EXEC) $(CMO_OBJECTS)

# Generate lexer
vm.ml: vm.mll
	$(OCAMLLEX) $<

# Generate parser
parser.ml parser.mli: parser.mly
	$(OCAMLYACC) $<

# General compilation rules
%.cmo: %.ml
	$(OCAMLC) -c $<

%.cmi: %.mli
	$(OCAMLC) -c $<

# Dependencies
ast.cmo ast.cmi: ast.ml
	$(OCAMLC) -c ast.ml

typecheck.cmo typecheck.cmi: typecheck.ml ast.cmi
	$(OCAMLC) -c typecheck.ml

parser.cmi: parser.mli ast.cmi
	$(OCAMLC) -c parser.mli

parser.cmo: parser.ml parser.cmi ast.cmi
	$(OCAMLC) -c parser.ml

vm.cmo vm.cmi: vm.ml parser.cmi
	$(OCAMLC) -c vm.ml

interpreter.cmo interpreter.cmi: interpreter.ml ast.cmi
	$(OCAMLC) -c interpreter.ml

test.cmo: test.ml ast.cmi vm.cmi parser.cmi typecheck.cmi interpreter.cmi
	$(OCAMLC) -c test.ml

# Clean generated files
clean:
	rm -f *.cmo *.cmi parser.ml parser.mli vm.ml $(EXEC)

.PHONY: all clean