OCAMLOPT ?= ocamlopt

all: heap

heap: leftist.ml main.ml
	$(OCAMLOPT) leftist.ml main.ml -o heap

test: leftist.ml test.ml
	$(OCAMLOPT) leftist.ml test.ml -o test_runner
	./test_runner

clean:
	rm -f heap test_runner *.cmi *.cmo *.cmx *.o

.PHONY: all test clean
