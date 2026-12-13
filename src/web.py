#!/usr/bin/env python3
"""Despachante web mínimo do ARA 386.

O núcleo matemático é todo em PureScript (src/Main.purs); este
arquivo só escuta em 127.0.0.1:3860 e repassa as rotas para o
executável, porque o núcleo compilado para Node é uma CLI.
"""
import json
import re
import subprocess
import sys
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path
from urllib.parse import parse_qs, urlparse

RAIZ = Path(__file__).resolve().parent.parent
BIN = RAIZ / "bin" / "ara386"
ROTAS_API = {"resumo", "relacoes", "normal", "burau", "fecho", "enlace"}
PALAVRA_RE = re.compile(r"^-?\d+(,-?\d+)*$")


def rodar(*args):
    r = subprocess.run([str(BIN), *args], capture_output=True, text=True,
                       timeout=120)
    return r.stdout


class Manipulador(BaseHTTPRequestHandler):
    def responder(self, codigo, corpo, tipo="application/json; charset=utf-8"):
        dados = corpo.encode("utf-8")
        self.send_response(codigo)
        self.send_header("Content-Type", tipo)
        self.send_header("Content-Length", str(len(dados)))
        self.end_headers()
        self.wfile.write(dados)

    def erro(self, codigo, mensagem):
        self.responder(codigo, json.dumps({"erro": mensagem},
                                           ensure_ascii=False))

    def do_GET(self):
        url = urlparse(self.path)
        if url.path == "/":
            self.responder(200, rodar("pagina"), "text/html; charset=utf-8")
            return
        if not url.path.startswith("/api/"):
            self.erro(404, "rota desconhecida")
            return
        rota = url.path[len("/api/"):]
        if rota not in ROTAS_API:
            self.erro(404, "rota desconhecida")
            return
        qs = parse_qs(url.query)
        n_txt = qs.get("n", ["3"])[0]
        palavra = qs.get("palavra", ["1,2,1"])[0]
        if not n_txt.isdigit() or not (2 <= int(n_txt) <= 8):
            self.erro(400, "n deve ser inteiro entre 2 e 8")
            return
        n = int(n_txt)
        if not PALAVRA_RE.match(palavra):
            self.erro(400, "palavra deve ser inteiros separados por vírgula")
            return
        gens = [int(g) for g in palavra.split(",")]
        if len(gens) > 80 or any(g == 0 or abs(g) >= n for g in gens):
            self.erro(400, "geradores devem satisfazer 1 <= |k| < n")
            return
        self.responder(200, rodar("api", rota, str(n), palavra).strip())

    def do_POST(self):
        self.erro(405, "método não permitido")

    do_PUT = do_POST
    do_DELETE = do_POST
    do_PATCH = do_POST

    def log_message(self, *args):
        pass


if __name__ == "__main__":
    porta = int(sys.argv[1]) if len(sys.argv) > 1 else 3860
    HTTPServer(("127.0.0.1", porta), Manipulador).serve_forever()
