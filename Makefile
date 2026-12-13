# Makefile do ARA 386 — Teoria das tranças em PureScript.

.PHONY: build test demo grafico serve clean

build:
	./bin/ara386 --version

test:
	sh tests/testes.sh

demo:
	./bin/ara386 demo

grafico:
	./bin/ara386 grafico > assets/grafico.svg

serve:
	./bin/ara386 --version
	python3 src/web.py 3860

clean:
	rm -rf output
