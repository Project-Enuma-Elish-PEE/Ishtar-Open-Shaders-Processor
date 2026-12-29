#!/usr/bin/env python3
"""Calibracao dos limiares de nuvem da Ishtar contra METAR.

Le observacoes METAR parseadas em CSV, no formato derivado em
dados/metar, ou METAR bruto, uma observacao por linha ou na
coluna metar de um CSV. Deriva umidade relativa pela formula
de Magnus, base convectiva zLCL = 125 (T - Td) em metros e
cobertura alvo pelos pontos medios em oitavos de FEW, SCT,
BKN e OVC. Ajusta URc e limiares so no conjunto de ajuste e
reporta o erro no conjunto de conferencia separado, sem
vazar: nenhum parametro usa a conferencia.

Uso com os dados reais do repo:

  python3 ferramentas/calibracao_metar.py \
    --ajuste dados/metar/SBKP_ajuste_2026-12-18_2026-12-23.csv \
    --conferencia dados/metar/SBKP_conferencia_2026-12-24_2026-12-28.csv

Sem argumentos usa o exemplo marcado como exemplo em
ferramentas/metar_exemplo.csv, que nao e observacao real.

Limite declarado: METAR e superficie de um aeroporto. So o
URc baixo e os limiares de superficie sao identificaveis
aqui. URc medio e alto, gradiente por camada, CAPE, subida
e inversao nao vem do METAR e continuam como estao no
Fortran. A ferramenta reporta candidato, nao promove
constante do modelo sozinha.
"""

import argparse
import csv
import json
import math
import re
import statistics
import sys
from pathlib import Path

COBERTURA_OITAVOS = {
    "FEW": 1.5 / 8,
    "SCT": 3.5 / 8,
    "BKN": 6.0 / 8,
    "OVC": 1.0,
    "VV": 1.0,
}
PE_M = 0.3048


def ur_de_magnus(temp_c, orvalho_c):
    """UR de 0 a 1 invertendo o ponto de orvalho de Magnus."""
    def gama(t):
        return 17.62 * t / (243.12 + t)
    return math.exp(gama(orvalho_c) - gama(temp_c))


def cobertura_base(ur, urc):
    """Cbase do Fortran: 1 - sqrt((1-UR)/(1-URc)) se UR > URc."""
    if ur <= urc:
        return 0.0
    return 1.0 - math.sqrt(max(0.0, (1.0 - ur) / (1.0 - urc)))


def parse_metar(texto):
    """Parseia os campos do METAR que a calibracao usa.

    Devolve dict com temp_c, orvalho_c, vento_kt, camadas
    como lista de (cobertura, base_m, cb_ou_tcu), cavok e
    teto_m. Campo ausente fica None, nunca zero inventado.
    """
    obs = {
        "temp_c": None, "orvalho_c": None, "vento_kt": None,
        "camadas": [], "cavok": False, "nsc": False,
        "teto_m": None, "metar_raw": texto.strip(),
    }
    for token in texto.split():
        if token == "CAVOK":
            obs["cavok"] = True
        elif token == "NSC":
            obs["nsc"] = True
        else:
            m = re.fullmatch(r"(VRB|\d{3})(\d{2,3})(?:G\d{2,3})?KT", token)
            if m:
                obs["vento_kt"] = float(m.group(2))
                continue
            m = re.fullmatch(r"(FEW|SCT|BKN|OVC|VV)(\d{3})(CB|TCU)?", token)
            if m:
                base_m = int(m.group(2)) * 100 * PE_M
                obs["camadas"].append(
                    (m.group(1), base_m, bool(m.group(3))))
                if m.group(1) in ("BKN", "OVC", "VV") \
                        and obs["teto_m"] is None:
                    obs["teto_m"] = base_m
                continue
            m = re.fullmatch(r"(M?\d{2})/(M?\d{2})", token)
            if m:
                def sinal(v):
                    return -float(v[1:]) if v.startswith("M") else float(v)
                obs["temp_c"] = sinal(m.group(1))
                obs["orvalho_c"] = sinal(m.group(2))
    return obs


def derivar(obs):
    """Acrescenta UR, zLCL, cobertura alvo e rotulos."""
    if obs["temp_c"] is None or obs["orvalho_c"] is None:
        return None
    obs = dict(obs)
    obs["ur"] = ur_de_magnus(obs["temp_c"], obs["orvalho_c"])
    obs["zlcl_m"] = 125.0 * (obs["temp_c"] - obs["orvalho_c"])
    coberturas = [COBERTURA_OITAVOS[c] for c, _, _ in obs["camadas"]]
    obs["cobertura_alvo"] = max(coberturas) if coberturas else 0.0
    baixas = [COBERTURA_OITAVOS[c] for c, base, _ in obs["camadas"]
              if base < 2000.0]
    obs["cobertura_baixa_alvo"] = max(baixas) if baixas else 0.0
    obs["base_m"] = obs["camadas"][0][1] if obs["camadas"] else None
    obs["tem_teto"] = obs["teto_m"] is not None
    obs["tem_cb_tcu"] = any(cb for _, _, cb in obs["camadas"])
    return obs


def ler_csv_parseado(caminho):
    observacoes = []
    with open(caminho, newline="", encoding="utf-8") as f:
        for linha in csv.DictReader(f):
            if linha.get("temp_c") not in (None, ""):
                camadas = []
                for i in range(1, 5):
                    cobertura = linha.get(f"skyc{i}") or ""
                    base = linha.get(f"skyl{i}_m") or ""
                    if cobertura in COBERTURA_OITAVOS and base:
                        bruto = linha.get("cloud_layers_raw") or ""
                        cb = bool(re.search(
                            rf"{cobertura}\d{{3}}(CB|TCU)", bruto))
                        camadas.append((cobertura, float(base), cb))
                teto = linha.get("ceiling_m") or ""
                vento = linha.get("wind_kt") or ""
                obs = {
                    "temp_c": float(linha["temp_c"]),
                    "orvalho_c": float(linha["dewpoint_c"]),
                    "vento_kt": float(vento) if vento else None,
                    "camadas": camadas,
                    "cavok": linha.get("cavok") == "1",
                    "nsc": linha.get("nsc") == "1",
                    "teto_m": float(teto) if teto else None,
                    "metar_raw": linha.get("metar_raw", ""),
                    "valid_utc": linha.get("valid_utc", ""),
                }
                # CB e TCU do derivado mandam sobre a regex.
                if linha.get("has_cb") == "1" or linha.get("has_tcu") == "1":
                    obs["camadas"] = [
                        (c, b, cb or i == 0)
                        for i, (c, b, cb) in enumerate(camadas)
                    ] or camadas
            elif linha.get("metar") or linha.get("metar_raw"):
                obs = parse_metar(linha.get("metar")
                                  or linha.get("metar_raw"))
            else:
                continue
            derivada = derivar(obs)
            if derivada is not None:
                observacoes.append(derivada)
    return observacoes


def ler_metar_bruto(caminho):
    observacoes = []
    for linha in Path(caminho).read_text(encoding="utf-8").splitlines():
        linha = linha.strip()
        if not linha or linha.startswith("#"):
            continue
        derivada = derivar(parse_metar(linha))
        if derivada is not None:
            observacoes.append(derivada)
    return observacoes


def ler(caminho):
    texto = Path(caminho).read_text(encoding="utf-8", errors="replace")
    primeira = texto.splitlines()[0] if texto.splitlines() else ""
    if "," in primeira and ("temp_c" in primeira or "metar" in primeira):
        return ler_csv_parseado(caminho)
    return ler_metar_bruto(caminho)


def erro_cobertura(observacoes, urc, campo):
    erros = [cobertura_base(o["ur"], urc) - o[campo]
             for o in observacoes]
    return {
        "mae": statistics.mean(abs(e) for e in erros),
        "rmse": math.sqrt(statistics.mean(e * e for e in erros)),
        "vies": statistics.mean(erros),
    }


def ajustar_urc(ajuste, campo):
    """Grade de URc minimizando o MAE so no ajuste."""
    candidatos = [u / 100 for u in range(30, 96)]
    return min(candidatos,
               key=lambda urc: erro_cobertura(ajuste, urc, campo)["mae"])


def metricas_classificacao(observacoes, prever, rotulo):
    tp = sum(1 for o in observacoes if prever(o) and o[rotulo])
    fp = sum(1 for o in observacoes if prever(o) and not o[rotulo])
    fn = sum(1 for o in observacoes if not prever(o) and o[rotulo])
    tn = sum(1 for o in observacoes if not prever(o) and not o[rotulo])
    sens = tp / (tp + fn) if tp + fn else 0.0
    espec = tn / (tn + fp) if tn + fp else 0.0
    return {
        "acuracia": (tp + tn) / max(1, len(observacoes)),
        "acuracia_balanceada": 0.5 * (sens + espec),
        "sensibilidade": sens, "especificidade": espec,
        "tp": tp, "fp": fp, "fn": fn, "tn": tn,
    }


def ajustar_limiar_ur_teto(ajuste):
    candidatos = [u / 100 for u in range(50, 100)]
    return max(candidatos, key=lambda limiar: metricas_classificacao(
        ajuste, lambda o: o["ur"] >= limiar, "tem_teto"
    )["acuracia_balanceada"])


def ajustar_limiares_cb_tcu(ajuste):
    """Grade zLCL maximo e UR minima para CB ou TCU."""
    melhor = None
    for zlcl in range(250, 4001, 250):
        for ur_min in [u / 100 for u in range(30, 91, 5)]:
            metrica = metricas_classificacao(
                ajuste,
                lambda o, z=zlcl, u=ur_min: o["zlcl_m"] <= z
                and o["ur"] >= u,
                "tem_cb_tcu")["acuracia_balanceada"]
            if melhor is None or metrica > melhor[0]:
                melhor = (metrica, zlcl, ur_min)
    return melhor[1], melhor[2]


def erro_base(observacoes, coeficiente):
    pares = [(o["base_m"], coeficiente * (o["temp_c"] - o["orvalho_c"]))
             for o in observacoes if o["base_m"] is not None]
    if not pares:
        return {"n": 0}
    erros = [previsto - observado for observado, previsto in pares]
    return {
        "n": len(pares),
        "mae_m": statistics.mean(abs(e) for e in erros),
        "vies_m": statistics.mean(erros),
    }


def ajustar_coeficiente_base(ajuste):
    """Minimos quadrados pela origem: base = a (T - Td)."""
    pares = [(o["temp_c"] - o["orvalho_c"], o["base_m"])
             for o in ajuste if o["base_m"] is not None]
    denominador = sum(x * x for x, _ in pares)
    if not denominador:
        return 125.0
    return sum(x * y for x, y in pares) / denominador


def calibrar(ajuste, conferencia):
    resultado = {
        "n_ajuste": len(ajuste), "n_conferencia": len(conferencia),
    }
    for campo, nome in [("cobertura_alvo", "cobertura_total"),
                        ("cobertura_baixa_alvo", "cobertura_baixa")]:
        urc_ajustado = ajustar_urc(ajuste, campo)
        resultado[nome] = {
            "urc_atual_baixo": 0.8,
            "urc_ajustado_so_no_ajuste": urc_ajustado,
            "erro_urc_atual_ajuste": erro_cobertura(ajuste, 0.8, campo),
            "erro_urc_atual_conferencia":
                erro_cobertura(conferencia, 0.8, campo),
            "erro_urc_ajustado_ajuste":
                erro_cobertura(ajuste, urc_ajustado, campo),
            "erro_urc_ajustado_conferencia":
                erro_cobertura(conferencia, urc_ajustado, campo),
        }
    limiar_teto = ajustar_limiar_ur_teto(ajuste)
    resultado["teto_bkn_ovc"] = {
        "limiar_ur_atual_proxy": 0.8,
        "limiar_ur_ajustado_so_no_ajuste": limiar_teto,
        "atual_ajuste": metricas_classificacao(
            ajuste, lambda o: o["ur"] >= 0.8, "tem_teto"),
        "atual_conferencia": metricas_classificacao(
            conferencia, lambda o: o["ur"] >= 0.8, "tem_teto"),
        "ajustado_ajuste": metricas_classificacao(
            ajuste, lambda o: o["ur"] >= limiar_teto, "tem_teto"),
        "ajustado_conferencia": metricas_classificacao(
            conferencia, lambda o: o["ur"] >= limiar_teto, "tem_teto"),
    }
    zlcl_limiar, ur_min = ajustar_limiares_cb_tcu(ajuste)
    resultado["cb_tcu"] = {
        "regra_atual_proxy": "zLCL < 3000 m, sem CAPE no METAR",
        "zlcl_max_ajustado_m": zlcl_limiar,
        "ur_min_ajustada": ur_min,
        "atual_ajuste": metricas_classificacao(
            ajuste, lambda o: o["zlcl_m"] < 3000, "tem_cb_tcu"),
        "atual_conferencia": metricas_classificacao(
            conferencia, lambda o: o["zlcl_m"] < 3000, "tem_cb_tcu"),
        "ajustado_ajuste": metricas_classificacao(
            ajuste,
            lambda o: o["zlcl_m"] <= zlcl_limiar and o["ur"] >= ur_min,
            "tem_cb_tcu"),
        "ajustado_conferencia": metricas_classificacao(
            conferencia,
            lambda o: o["zlcl_m"] <= zlcl_limiar and o["ur"] >= ur_min,
            "tem_cb_tcu"),
    }
    coeficiente = ajustar_coeficiente_base(ajuste)
    resultado["base_primeira_camada"] = {
        "coeficiente_atual_m_por_grau": 125.0,
        "coeficiente_ajustado_so_no_ajuste": coeficiente,
        "erro_atual_ajuste": erro_base(ajuste, 125.0),
        "erro_atual_conferencia": erro_base(conferencia, 125.0),
        "erro_ajustado_ajuste": erro_base(ajuste, coeficiente),
        "erro_ajustado_conferencia": erro_base(conferencia, coeficiente),
    }
    return resultado


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ajuste", help="CSV ou METAR bruto de ajuste")
    parser.add_argument("--conferencia",
                        help="CSV ou METAR bruto de conferencia")
    parser.add_argument("--json", action="store_true",
                        help="imprime o resultado inteiro em JSON")
    args = parser.parse_args()
    raiz = Path(__file__).resolve().parent
    if args.ajuste and args.conferencia:
        ajuste = ler(args.ajuste)
        conferencia = ler(args.conferencia)
        origem = f"ajuste {args.ajuste}, conferencia {args.conferencia}"
    elif args.ajuste or args.conferencia:
        parser.error("passe --ajuste e --conferencia juntos")
    else:
        exemplo = raiz / "metar_exemplo.csv"
        todas = ler(exemplo)
        corte = len(todas) * 3 // 5
        ajuste, conferencia = todas[:corte], todas[corte:]
        origem = "EXEMPLO marcado como exemplo, nao e observacao real"
    if not ajuste or not conferencia:
        print("erro: conjunto vazio depois do parse", file=sys.stderr)
        return 1
    resultado = calibrar(ajuste, conferencia)
    resultado["origem"] = origem
    if args.json:
        print(json.dumps(resultado, indent=2, ensure_ascii=False))
        return 0
    print(f"calibracao METAR: {origem}")
    print(f"n ajuste {resultado['n_ajuste']}, "
          f"n conferencia {resultado['n_conferencia']}")
    for nome in ("cobertura_total", "cobertura_baixa"):
        r = resultado[nome]
        print(f"{nome}: URc atual 0,80 MAE ajuste "
              f"{r['erro_urc_atual_ajuste']['mae']:.3f} conferencia "
              f"{r['erro_urc_atual_conferencia']['mae']:.3f}; "
              f"URc ajustado {r['urc_ajustado_so_no_ajuste']:.2f} "
              f"MAE ajuste {r['erro_urc_ajustado_ajuste']['mae']:.3f} "
              f"conferencia "
              f"{r['erro_urc_ajustado_conferencia']['mae']:.3f}")
    r = resultado["teto_bkn_ovc"]
    print(f"teto BKN/OVC: limiar UR atual 0,80 acuracia balanceada "
          f"ajuste {r['atual_ajuste']['acuracia_balanceada']:.3f} "
          f"conferencia {r['atual_conferencia']['acuracia_balanceada']:.3f}; "
          f"ajustado {r['limiar_ur_ajustado_so_no_ajuste']:.2f} "
          f"ajuste {r['ajustado_ajuste']['acuracia_balanceada']:.3f} "
          f"conferencia "
          f"{r['ajustado_conferencia']['acuracia_balanceada']:.3f}")
    r = resultado["cb_tcu"]
    print(f"CB/TCU: regra atual zLCL < 3000 m acuracia balanceada "
          f"ajuste {r['atual_ajuste']['acuracia_balanceada']:.3f} "
          f"conferencia {r['atual_conferencia']['acuracia_balanceada']:.3f}; "
          f"ajustada zLCL <= {r['zlcl_max_ajustado_m']} m e UR >= "
          f"{r['ur_min_ajustada']:.2f} ajuste "
          f"{r['ajustado_ajuste']['acuracia_balanceada']:.3f} "
          f"conferencia "
          f"{r['ajustado_conferencia']['acuracia_balanceada']:.3f}")
    r = resultado["base_primeira_camada"]
    print(f"base primeira camada: coeficiente atual 125 m/grau MAE "
          f"ajuste {r['erro_atual_ajuste'].get('mae_m', float('nan')):.0f} m "
          f"conferencia "
          f"{r['erro_atual_conferencia'].get('mae_m', float('nan')):.0f} m; "
          f"ajustado {r['coeficiente_ajustado_so_no_ajuste']:.1f} m/grau "
          f"MAE ajuste {r['erro_ajustado_ajuste'].get('mae_m', float('nan')):.0f} m "
          f"conferencia "
          f"{r['erro_ajustado_conferencia'].get('mae_m', float('nan')):.0f} m")
    print("candidato nao promovido sozinho: METAR de superficie "
          "nao calibra URc medio e alto, Gamma, CAPE, subida "
          "nem inversao.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
