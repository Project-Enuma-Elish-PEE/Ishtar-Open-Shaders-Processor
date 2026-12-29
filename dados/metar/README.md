# Dados METAR para calibracao

Observacao publica real, copiada so o necessario para a
ferramenta de calibracao reproduzir os numeros.

- Fonte: Iowa Environmental Mesonet (IEM), Iowa State
  University, arquivo ASOS/AWOS/METAR,
  https://mesonet.agron.iastate.edu/request/download.phtml
- Aeroporto: SBKP, Viracopos, Campinas, SP, lat -23.0074,
  lon -47.1345, elevacao 661 m segundo o CSV do IEM.
- Periodo: 2026-12-18 a 2026-12-28 UTC, 281 observacoes.
- Ajuste: `SBKP_ajuste_2026-12-18_2026-12-23.csv`, 153
  observacoes de 2026-12-18 a 2026-12-23 UTC.
- Conferencia: `SBKP_conferencia_2026-12-24_2026-12-28.csv`,
  128 observacoes de 2026-12-24 a 2026-12-28 UTC, dias
  distintos dos do ajuste, sem vazamento.
- SHA-256 do CSV bruto do IEM de onde estes derivados
  sairam:
  `4aaef13f1ab00efbaaa6aac319ab3b8d4463b04af7b65dadcc2c27dc6074a017`
- Campos derivados em SI com o METAR bruto em `metar_raw`.
  CAVOK e NSC vem sem camada no CSV decodificado e nao sao
  dado faltante. Vento variavel VRB vem sem direcao.
  Temperatura e orvalho tem resolucao de 1 grau C no texto
  bruto. O IEM declara pouco controle de qualidade.

Limite: um aeroporto em 11 dias de verao convectivo no
interior de SP. Serve para calibrar e conferir
comportamento nesse regime, nao e climatologia, nao cobre
bem estrato baixo persistente nem outro bioma, e a base
reportada e a do aerodromo, nao um perfil vertical.

Uso:

```
python3 ferramentas/calibracao_metar.py \
  --ajuste dados/metar/SBKP_ajuste_2026-12-18_2026-12-23.csv \
  --conferencia dados/metar/SBKP_conferencia_2026-12-24_2026-12-28.csv
```
