#!/usr/bin/env python3
"""Gera assets/demo.gif e assets/print.png (820x460) da demo real.

Estilo: macramê sobre mesa de madeira — tábuas marrons, cartão de
papel creme, cordões coloridos trançados no topo, etiqueta escrita
à mão. Sem gradientes nem efeitos.
"""
import subprocess
import sys
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

RAIZ = Path(__file__).resolve().parent.parent
LARG, ALT = 820, 460
MADEIRA_1 = (150, 101, 58)
MADEIRA_2 = (162, 113, 69)
MADEIRA_LINHA = (110, 72, 37)
PAPEL = (246, 236, 215)
TINTA = (58, 42, 26)
MARROM = (93, 61, 34)
CORDOES = [(179, 58, 58), (31, 122, 109), (217, 164, 65), (122, 74, 140)]


def fonte(tamanho, negrito=False, serifada=True):
    if serifada:
        nomes = [
            "/usr/share/fonts/truetype/dejavu/DejaVuSerif-Bold.ttf"
            if negrito else "/usr/share/fonts/truetype/dejavu/DejaVuSerif.ttf",
            "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf",
        ]
    else:
        nomes = [
            "/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf"
            if negrito else "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf",
        ]
    for nome in nomes:
        try:
            return ImageFont.truetype(nome, tamanho)
        except OSError:
            continue
    return ImageFont.load_default()


def mesa(d):
    for i in range(8):
        cor = MADEIRA_1 if i % 2 == 0 else MADEIRA_2
        d.rectangle([0, i * 58, LARG, (i + 1) * 58], fill=cor)
        d.line([0, i * 58, LARG, i * 58], fill=MADEIRA_LINHA, width=2)


def tranca(d, x0, y0, largura, altura):
    """Três cordões cruzando (sigma1 sigma2 sigma1) no topo do cartão."""
    xs = [x0 + largura * i // 2 for i in range(3)]
    passos = [(0, 1), (1, 2), (0, 1)]
    pos = [0, 1, 2]  # posição de cada cordão
    pontos = {rotulo: [(xs[pos[rotulo]], y0)] for rotulo in range(3)}
    for s, (i, _j) in enumerate(passos):
        y = y0 + altura * (s + 1) // 3
        rotulos = [None] * 3
        for rotulo in range(3):
            rotulos[pos[rotulo]] = rotulo
        rotulos[i], rotulos[i + 1] = rotulos[i + 1], rotulos[i]
        for p, rotulo in enumerate(rotulos):
            pos[rotulo] = p
            pontos[rotulo].append((xs[p], y))
    for rotulo in range(3):
        d.line(pontos[rotulo], fill=TINTA, width=9, joint="curve")
    for rotulo in range(3):
        d.line(pontos[rotulo], fill=CORDOES[rotulo], width=5, joint="curve")
    for x in xs:
        d.ellipse([x - 5, y0 - 5, x + 5, y0 + 5], fill=MARROM)


def quadro(linhas, destaque=None):
    img = Image.new("RGB", (LARG, ALT), MADEIRA_1)
    d = ImageDraw.Draw(img)
    mesa(d)
    d.rectangle([36, 26, LARG - 37, ALT - 27], fill=PAPEL,
                outline=MARROM, width=2)
    tranca(d, 86, 52, 120, 54)
    d.text((248, 62), "ARA 386 · TEORIA DAS TRANÇAS",
           font=fonte(17, negrito=True), fill=TINTA)
    d.text((248, 90), "Cordões que não se soltam",
           font=fonte(15), fill=(122, 74, 33))
    # etiqueta escrita à mão
    d.rectangle([596, 48, 752, 84], fill=(255, 248, 230),
                outline=MARROM, width=1)
    d.text((674, 66), "nó nº 386", font=fonte(15, serifada=False),
           fill=TINTA, anchor="mm")
    d.line([64, 122, LARG - 64, 122], fill=CORDOES[0], width=3)
    y = 138
    for i, linha in enumerate(linhas):
        cor = CORDOES[0] if i == destaque else TINTA
        f = fonte(14, negrito=linha.startswith("NÓ"), serifada=False)
        d.text((60, y), linha[:88], font=f, fill=cor)
        y += 22
        if y > ALT - 58:
            break
    d.text((LARG // 2, ALT - 44), "ARA 386 · macramê, forma normal e Burau",
           font=fonte(13), fill=(122, 74, 33), anchor="mm")
    return img


def main():
    demo = subprocess.run([str(RAIZ / "bin" / "ara386"), "demo"],
                          capture_output=True, text=True, check=True).stdout
    linhas = [l for l in demo.splitlines() if l.strip()]
    quadro(linhas[:12]).save(RAIZ / "assets" / "print.png")
    paginas = [linhas[i:i + 12] for i in range(0, len(linhas), 12)]
    quadros = []
    for pagina in paginas:
        for corte in range(2, len(pagina) + 1, 2):
            quadros.append(quadro(pagina[:corte], destaque=corte - 1))
        quadros.append(quadro(pagina))
    duracao = max(200, 15000 // len(quadros))
    quadros[0].save(RAIZ / "assets" / "demo.gif", save_all=True,
                    append_images=quadros[1:], duration=duracao, loop=0)
    print(f"{len(quadros)} quadros, {duracao} ms cada, "
          f"total {len(quadros) * duracao / 1000:.1f} s")
    return 0


if __name__ == "__main__":
    sys.exit(main())
