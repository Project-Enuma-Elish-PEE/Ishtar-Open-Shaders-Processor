# Ishtar Open Shaders-Processor

Ferramenta de texturas procedurais e shaders calculados no servidor para o
Project Enuma Elish. O servidor calcula, o client recebe o buffer pronto.
Ishtar, deusa do amor e da beleza, cuida da parte bonita do mundo que o
Enki gera e o Temenanki transmite.

Primeira iteracao, versao 0.1.0. Quatro geradores deterministicos por
semente: processamento de tipo, ceu, iluminacao e agua.

## Desenho e fronteiras

- `fortran/ishtar.f90`: nucleo em Fortran, como pedido. Processamento de
  tipo, geracao do ceu, iluminacao e agua vivem aqui, em loops numericos
  puros sobre ruido de valor periodico e fBm. Biblioteca chamavel via
  C ABI com `bind(C)`: `ishtar_versao()` e `ishtar_gerar(...)`, saida
  RGBA8 linha a linha, origem no canto superior esquerdo.
- `src/lib.rs`: mecanismo em Rust. Fila simples de pedidos, cache por
  chave completa (tipo, semente, dimensoes, tempo, elevacao e azimute do
  sol), chamada ao nucleo Fortran e serializacao do buffer pronto para
  transmitir.
- `src/main.rs`: comandos `amostras`, `smoke` e `bench`.
- `java/IshtarPreview.java`: interface Java minima de preview das
  amostras, Swing sem dependencias, no padrao dos launchers do Enki e do
  Temenanki. Java 17 ou maior.

O mecanismo pode mudar de linguagem sem tocar no calculo: a fronteira e a
C ABI do nucleo Fortran. Rust e o mecanismo atual porque o Temenanki
server ja e Rust.

## Geradores

- `tipo`: classifica cada pixel em agua, areia, grama, floresta, rocha ou
  neve por altura, umidade e inclinacao de um campo procedural proprio.
- `ceu`: gradiente por elevacao do sol, disco solar com halo, nuvem fBm
  com deslocamento por tempo e tinta de por do sol com sol baixo.
- `agua`: ondas fBm com normal por diferenca finita, difuso e especular
  do sol, espuma nos cumes.
- `iluminacao`: cor do tipo sombreada pela normal do campo de altura e
  pela direcao do sol.

Ruido periodico: as texturas de agua, tipo e iluminacao fecham nas
bordas e podem repetir em tile. O ceu e panorama, nao tile.

## Pacote de transmissao

`Textura::serializar()` produz cabecalho little-endian de 48 bytes mais
payload RGBA cru, no espirito do protocolo binario v1 do Temenanki:

```
"ISHT" | versao u16 | tipo u8 | reservado u8 | largura u32 | altura u32 |
semente i64 | tempo f32 | sol_elev f32 | sol_azim f32 |
tamanho_payload u32 | fnv1a64 do payload u64 | payload RGBA8
```

Uma textura 512x512 viaja com 1.048.624 bytes. Compressao do payload
fica para a integracao, quando o formato final for combinado com a
Haruna.

## Como pluga no Temenanki-Server

Hoje o Temenanki-Online tem `server/` em Rust que carrega o `.bin` do
Enki e transmite chunks por TCP no protocolo v1, e o cliente pede chunks
ao redor do jogador. Quando a Haruna separar o Temenanki-Server do
Client, a Ishtar entra como biblioteca do lado do servidor:

1. O servidor adiciona a Ishtar como dependencia de caminho, do mesmo
   jeito que ja usa a biblioteca do Enki por caminho.
2. Pedido de textura do client vira um `Pedido` na fila do `Mecanismo`.
3. Cache hit responde sem recalcular. Cache miss chama o nucleo Fortran
   uma vez e guarda o resultado para os proximos clients.
4. A resposta viaja como pacote serializado, ao lado das mensagens
   `WORLD`, `CHUNK` e `PROPS` do protocolo, com tipo de mensagem novo a
   combinar com a Haruna. Nada disso foi inventado aqui: o formato acima
   e proposta desta ferramenta, nao API existente do Temenanki.

O que nao foi confirmado lendo os repositorios: tipos internos do
`World` do Enki alem dos campos por celula citados no README (`height`,
`water`, `river`, `temp`, `humid`, `color`), detalhes do protocolo alem
do resumo v1 e qualquer API de textura, que nao existe ainda nos dois
projetos. A classificacao de tipo desta iteracao usa campo procedural
proprio; ligar nos campos reais do Enki e o proximo passo combinado.

## Build e uso

Pre-requisitos: Rust, gfortran e, para o preview, Java 17 ou maior.

```
cargo build --release
./target/release/ishtar smoke
./target/release/ishtar amostras amostras
./target/release/ishtar bench
cd java && javac -d out IshtarPreview.java && java -cp out IshtarPreview ../amostras
```

Se o gfortran estiver fora do PATH, aponte `GFORTRAN` para o binario no
build e garanta a `libgfortran` no caminho de bibliotecas ao rodar.

## Numeros medidos

Maquina da medicao: VM Linux x86_64, 4 nucleos visiveis de AMD EPYC
9D25, AVX2 e AVX-512 disponiveis, gfortran 16.2.0 com `-O3`, um thread.
Nao e o T490 nem o servidor final, entao trate como ordem de grandeza.

Mediana de 5 geracoes por tamanho, semente variando:

| gerador | 256x256 | 512x512 | 1024x1024 | pacote 512x512 |
| --- | --- | --- | --- | --- |
| ceu | 6,33 ms | 25,19 ms | 101,14 ms | 1.048.624 bytes |
| agua | 15,27 ms | 62,01 ms | 250,12 ms | 1.048.624 bytes |
| tipo | 19,65 ms | 80,69 ms | 332,69 ms | 1.048.624 bytes |
| iluminacao | 36,05 ms | 149,11 ms | 571,98 ms | 1.048.624 bytes |

O smoke cobre os quatro geradores, buffer completo, alfa opaco,
determinismo por semente, sensibilidade a semente, cache hit e miss
pela fila, contadores, serializacao com hash conferido e erro limpo em
dimensao zero. Amostras reais em `amostras/`: `ceu.png`,
`ceu-por-do-sol.png`, `agua.png`, `tipo.png` e `iluminacao.png`, todas
com semente 7.

## Limites honestos

- Um thread so. Paralelizar por linhas no Fortran ou por pedidos no Rust
  e caminho obvio, ainda nao feito.
- Iluminacao e a mais cara porque avalia o campo de altura varias vezes
  por pixel. Cache de altura por semente corta isso, ainda nao feito.
- Sem compressao no pacote: RGBA cru. PNG das amostras usa blocos stored,
  sem compressao de verdade, so para preview.
- Campo de tipo proprio, ainda nao ligado aos campos do Enki.
- Ceu e panorama simples, sem equiretangular de verdade nem estrelas.
- Preview Java conferido em modo headless e por compilacao. Janela Swing
  nao foi aberta na maquina da medicao, que nao tem display.

## Licenca

AGPL v3, como o Enki e o Temenanki. Ver `LICENSE`.
