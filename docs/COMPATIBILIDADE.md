# Compatibilidade de hardware da Ishtar

CPU somente, sem GPU em nenhum caminho. Alvo declarado por Mateus
em 2026-12-30: do Asus EeePC 701, Celeron M de 900 MHz, 512 MiB,
x86 de 32 bits e tela 800x480, ate um ThinkPad P recente, com
SPARC e UltraSPARC cobertos no desenho. Este documento diz o que
o codigo faz por cada maquina, o que foi medido e o que ainda nao
foi provado em hardware real.

## Perfil adaptativo

O perfil decide teto de resolucao, cache em itens e em bytes,
threads do OpenMP, panorama de astronomia, tamanho das amostras
e heap sugerido da interface Java.

| Perfil | Quando | Maximo | Cache | Threads | Panorama | Amostra | Heap Java |
|---|---|---|---|---|---|---|---|
| minimo | ate 768 MiB ou tela 800x480 | 800x512, 384000 pixels | 4 itens, 8 MiB | 1 | 512x256, 1 vaga, 2500 estrelas | 256 | 96 MiB |
| baixo | ate 2 GiB | 1024x1024 | 16 itens, 32 MiB | ate 4 | 768x384, 2 vagas, 5000 estrelas | 384 | 192 MiB |
| equilibrado | ate 16 GiB | 4096x4096, 8 Mpix | 64 itens, 128 MiB | ate 16 | 1024x512, 4 vagas, 9000 estrelas | 512 | 512 MiB |
| alto | acima de 16 GiB ou pedido | 4096x4096, 16 Mpix | 128 itens, 256 MiB | ate 64 | 1024x512, 4 vagas, 9000 estrelas | 512 | 1024 MiB |

Deteccao, nesta ordem: variaveis de ambiente, limite de memoria
do cgroup, memoria total do Linux em /proc/meminfo, tela
declarada e numero de nucleos. Sem leitura de memoria, como no
Solaris, 32 bits comeca em baixo e 64 bits em equilibrado. O
relatorio sai com um comando, em qualquer maquina:

```
./target/release/ishtar hardware
./target/release/ishtar --perfil minimo hardware
ISHTAR_TELA=800x480 ./run.sh hardware
```

Opcoes globais da CLI, antes ou depois do comando: --perfil
minimo, baixo, equilibrado, alto ou auto, --threads N,
--memoria-mb N e --tela 800x480. Variaveis de ambiente
equivalentes e mais finas: ISHTAR_PERFIL, ISHTAR_THREADS,
OMP_NUM_THREADS, ISHTAR_MEMORIA_MB, ISHTAR_TELA,
ISHTAR_MAX_LADO, ISHTAR_MAX_PIXELS, ISHTAR_CACHE_MB,
ISHTAR_CACHE_ITENS, ISHTAR_PANORAMA_LARGURA,
ISHTAR_PANORAMA_VAGAS, ISHTAR_ESTRELAS e ISHTAR_SEM_OPENMP.

Pedido acima do perfil e recusado com o teto e o caminho para
subir o perfil na mensagem, nunca com alocacao que estoura a
maquina. Quem usa a biblioteca com orcamento proprio continua
com gerar direto, que so confere o teto absoluto de lado 16384
e area 64 Mpix. gerar_com_limites, gerar_material_com_limites e
o Mecanismo aplicam o perfil. O mecanismo despeja o menos usado
recente ate caber em itens e em bytes, e textura maior que o
teto em bytes nao entra no cache.

## Memoria, conta honesta

Bytes vivos de uma geracao, sem cache e sem copia do pacote:
RGBA de saida, 4 bytes por pixel, mais buffer de radiancia do
ceu em real32, 12 bytes por pixel, mais o panorama de
astronomia quando houver ceu com astros. O comando hardware
imprime a estimativa. No perfil minimo, ceu 512x256 estima
cerca de 3,5 MiB vivos. Medido nesta maquina de build, x86_64:
smoke-rapido no perfil minimo com RSS maximo de 11,4 MiB e
binario release de 798 KiB com strip. Isso e medicao do
processo Rust e Fortran, sem a interface Java.

O PNG de amostra e escrito em fluxo, linha a linha, com um
bloco de trabalho de 64 KiB. A compressao do pacote reutiliza
buffers de linha e guarda posicoes LZ em u32. O cache do
panorama no nucleo Fortran respeita largura, vagas e estrelas
do perfil, e reduzir vagas libera a memoria na hora.

Campos do mundo, gerar_campos, superficie_agua, sombra e
fluxo, nao sao apertados pelo perfil de textura, porque quem
chama com o mundo na mao decide o orcamento da grade. O teto
duro e grade 16384, para o indice caber em 32 bits. Estimativa
por celula dentro do Fortran: superficie cerca de 29 bytes,
sombra cerca de 24 bytes, fluxo cerca de 56 bytes, fora os
campos de entrada e a saida de quem chama. Grade grande em
maquina pequena e decisao de quem chama, declarada aqui.

## EeePC 701 e x86 de 32 bits

Alvo Rust i686-unknown-linux-gnu, com target-cpu pentium-m
fixado em .cargo/config.toml deste repositorio: SSE2 e nada
alem, sem SSE3, sem AVX e sem instrucao que o Celeron M nao
tem. O build Fortran nao usa march native em nenhum caminho.
Contas de tamanho sao checadas em u64 antes de alocar, entao
32 bits recusa limpo em vez de estourar usize ou u32.

```
ISHTAR_PERFIL=minimo ISHTAR_OPENMP=0 ./run.sh smoke-rapido
ISHTAR_TELA=800x480 ./run.sh
```

No perfil minimo o run.sh nao baixa toolchain, compila com um
job de cargo, pula as amostras antes da interface, abre a
janela em 800x480 com heap Java de 96 MiB e coletor serial, e
a interface comeca com textura 256 e preview ao vivo
desligado. Ceu continua sendo o gerador caro: nesta maquina
de build, serial em um nucleo, ceu cumulus 512x256 levou
1,87 s. No Celeron M de 900 MHz vai levar bem mais, e isso
ainda nao foi medido no 701 de verdade. Agua, tipo, iluminacao
e material em 256 sao o caminho confortavel dele.

## ThinkPad P e maquina grande

Perfil alto libera 4096x4096, cache de 256 MiB e ate 64
threads. Nada no desenho pede GPU, entao placa de video do
ThinkPad P fica livre para quem apresenta. Quem quiser teto
maior declara ISHTAR_MAX_PIXELS e ISHTAR_CACHE_MB, sabendo que
o teto absoluto de textura e 64 Mpix e o pacote tem payload
u32.

## SPARC, UltraSPARC e big-endian

Desenho coberto, prova em hardware ainda pendente. Os pontos
que costumam quebrar em SPARC foram tratados um a um:

- Endian: pacote de transmissao e little-endian explicito byte
  a byte, PNG e big-endian explicito, deslocamento LZ e
  little-endian explicito. Payload RGBA e ordem de bytes, sem
  palavra para inverter. O smoke confere os bytes do cabecalho.
- Byte RGBA no Fortran nao depende de overflow na conversao
  para integer de 1 byte. Valor acima de 127 subtrai 256, mesmo
  padrao de bits em complemento de dois, em qualquer endian.
- Alinhamento: nenhum cast de ponteiro desalinhado no Rust, e
  os buffers que cruzam a C ABI sao Vec alinhados ou alocacao
  do Fortran. SPARC pune acesso desalinhado com trap, entao
  isso e regra, nao detalhe.
- 32 bits: grade, textura e payload com teto checado, como no
  x86 de 32 bits. SPARC de 32 bits comeca no perfil baixo sem
  leitura de memoria, e ISHTAR_PERFIL corrige.
- Alvos Rust conhecidos: sparc-unknown-linux-gnu,
  sparc64-unknown-linux-gnu e sparcv9-sun-solaris, todos
  big-endian. A disponibilidade de std varia por alvo e por
  versao do Rust, alvo tier 3 pede build-std. Isso e limite do
  ecossistema Rust, declarado, nao escondido atras de promessa.
- Fortran em SPARC: gfortran em Linux sparc64 e o caminho
  esperado, Oracle Fortran em Solaris e o caminho sondado por
  flag. OpenMP e sondado compilando, nunca rodando a sonda,
  entao cross funciona e maquina sem libgomp cai para serial.

Cross de exemplo, com compilador Fortran do alvo instalado:

```
GFORTRAN=sparc64-linux-gnu-gfortran AR=sparc64-linux-gnu-ar \
  cargo build --release --target sparc64-unknown-linux-gnu
```

O linker do alvo e configuracao de quem compila, em
.cargo/config.toml local, porque caminho de toolchain muda por
maquina. Sem std para o alvo, o erro aparece no cargo, antes
de qualquer codigo da Ishtar.

## Fortran, OpenMP e o fallback sem Fortran

Geracao exige Fortran, por desenho da Haruna. O que existe de
fallback e honesto:

- Sem OpenMP: ISHTAR_OPENMP=0, ou sonda que falha no modo
  auto, compila serial. As diretivas viram comentario, o
  omp_lib sai por guarda de pre-processador e o resultado e o
  mesmo, so mais lento. definir_nucleos devolve 1.
- Compilador Fortran qualquer: GFORTRAN aponta o binario. O
  build reconhece gfortran, flang, ifx, ifort e Oracle por
  nome, sonda a flag de OpenMP entre -fopenmp, -qopenmp e
  -xopenmp, e escolhe o runtime da familia.
  ISHTAR_FORTRAN_FLAGS e ISHTAR_FORTRAN_LIBS corrigem o resto.
- Sem Fortran: ISHTAR_SEM_FORTRAN=1 compila um stub em C com a
  mesma C ABI, versao 0 e status 99 em tudo que gera. Perfil,
  hardware e smoke-rapido funcionam para diagnostico de
  portagem. Nenhuma textura e fingida.

## Java

Interface Swing opcional, Java 17 ou maior, bytecode com
--release 17 e nenhuma dependencia. Em tela 800x480 a janela
cabe na tela, o divisor encolhe, o console encolhe, a textura
padrao cai para 256, os spinners respeitam o teto do perfil e
o processo filho recebe --perfil minimo e ISHTAR_TELA. O
run.sh poe heap pelo perfil e desenho CPU somente, sem OpenGL
nem XRender. Onde nao houver JDK 17, como SPARC antigo ou
distribuicao velha no 701, a CLI continua inteira e a
interface e a parte que fica de fora, declarado.

## O que nao e prometido

- Bits identicos entre arquiteturas. A politica de entropia da
  Haruna continua valendo: semente da reprodutibilidade na
  mesma maquina e no mesmo build. Pacote, hash e compressao
  sao exatos sobre os bytes produzidos.
- Desempenho medido no EeePC 701, em UltraSPARC ou em SPARC
  de 32 bits. Nenhum dos tres estava na bancada desta rodada.
  O que esta provado aqui: perfil minimo simulado, caminho
  serial sem OpenMP, stub sem Fortran, Java headless no perfil
  minimo, suite completa na maquina de build e cargo check do
  codigo Rust para i686-unknown-linux-gnu e
  sparc64-unknown-linux-gnu, que passaram nesta bancada com o
  stub sem Fortran. sparc-unknown-linux-gnu de 32 bits e
  sparcv9-sun-solaris pararam em E0463, std nao instalada para
  esses alvos aqui, antes de qualquer codigo da Ishtar.
- std do Rust para todo alvo SPARC. Depende do alvo e da
  versao, como dito acima.

## Validacao desta rodada

```
./run.sh smoke-rapido
ISHTAR_PERFIL=minimo ./run.sh smoke-rapido
ISHTAR_OPENMP=0 ./run.sh smoke-rapido
ISHTAR_SEM_FORTRAN=1 ./run.sh hardware
ISHTAR_SEM_FORTRAN=1 ./run.sh smoke-rapido
./validar.sh rapido
./target/release/ishtar smoke
ISHTAR_SEM_FORTRAN=1 cargo check --release --target i686-unknown-linux-gnu
ISHTAR_SEM_FORTRAN=1 cargo check --release --target sparc64-unknown-linux-gnu
```
