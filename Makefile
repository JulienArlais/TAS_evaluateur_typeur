LEX_ML = ocamllex
YACC_ML = ocamlyacc
OCAMLC = ocamlc

all: main eval

main: parser main.ml
	$(OCAMLC) -o main ast.cmo lexer.cmo parser.cmo main.ml

eval: parser eval.ml
	$(OCAMLC) -o eval ast.cmo lexer.cmo parser.cmo main.cmo eval.ml

parser: ast.ml lexer.mll parser.mly
	$(OCAMLC) -c ast.ml
	$(LEX_ML) -o lexer.ml lexer.mll
	$(YACC_ML) -b parser parser.mly
	$(OCAMLC) -c parser.mli
	$(OCAMLC) -c lexer.ml
	$(OCAMLC) -c parser.ml

clean:
	rm -f *.cmo
	rm -f *.cmi
	rm -f main
	rm -f lexer.ml
	rm -f parser.mli
	rm -f parser.ml
	rm -f *~