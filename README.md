# Ishtar Open Shaders-Processor

Ferramenta de texturas procedurais e shaders calculados no servidor para o
Project Enuma Elish. O servidor calcula, o client recebe o buffer pronto.
Ishtar, deusa do amor e da beleza, cuida da parte bonita do mundo que o
Enki gera e o Temenanki transmite. Responsabilidade corrigida por Mateus
em 2026-12-28: o Enki gera o mundo e o espalhamento das arvores, a
Ishtar so mostra. Textura, iluminacao, agua, ceu e a apresentacao das
arvores geradas pelo Enki sao da Ishtar. Espalhamento de arvores nao e
da Ishtar.

Iteracao 3 cientifica, versao 0.4.0, agua inteira da Ishtar sem o campo `water` do Enki, ceu fisico completo com ozonio e nuvem volumetrica dos 10 generos, calculos trazidos por Mateus de especialistas consultados por ele, sem identificacao. Base auditavel para Mateus completar
e para a Haruna revisar e mudar. Nao e nivel Haruna e nao promete ser.
Formulas, fontes, aproximacoes e escolhas artisticas em
[docs/CIENCIAS.md](docs/CIENCIAS.md).

## Politica de entropia

Correcao da Haruna: o shader roda so no servidor e pode ser entropico,
nao precisa ser bit a bit preciso como o gerador de mundo Enki. Placa de
video tambem e liberada. A semente da reprodutibilidade pratica na mesma
maquina e no mesmo build, sem promessa de bits identicos entre CPU, GPU,
compiladores ou arquiteturas. Cache, pacote, hash e compressao continuam
exatos sobre os bytes produzidos. GPU e caminho opcional desenhado atras
da mesma C ABI, nao verificado: a maquina de medicao nao tem GPU.

## Desenho e fronteiras

- `fortran/ishtar.f90`: nucleo Fortran em precisao dupla `real64`.
  Processamento de tipo, ceu, iluminacao e agua, com gradiente analitico
  de ruido, fBm, altura e ondas. C ABI com `bind(C)`: `ishtar_versao()`
  igual a 3, `ishtar_gerar_nuvem(...)` com genero de nuvem,
  `ishtar_gerar(...)` de compatibilidade com cumulus,
  `ishtar_gerar_campos(...)` sem o campo `water`,
  `ishtar_superficie_agua(...)` com nivel e profundidade da regra
  dela e `ishtar_gerar_normal_agua(...)`, saida RGBA8.
- `fortran/validacao.f90` e `validar.sh`: suite de confirmacao matematica
  rerodavel, mais o smoke do mecanismo.
- `src/lib.rs`: mecanismo Rust. Fila, cache por chave completa, chamada
  ao Fortran, pacote de transmissao cru ou comprimido sem perda,
  adaptador dos campos do Enki e apresentacao das arvores que o Enki
  gerou, sem logica de espalhamento.
- `src/main.rs`: comandos `gerar` (um pedido com tipo, seed, tamanho,
  tempo, sol e `--genero` de nuvem, com linhas PROGRESS como o motor
  do Enki), `tipos`, `generos` e `params` para a interface montar
  combos e aba Avancado, mais `amostras` com os 10 generos, `smoke` e
  `bench`. Faixas conferidas no binario tambem,
  interface nao e fronteira de confianca.
- `java/IshtarPreview.java`: interface de gerador Swing sem
  dependencias, Java 17 ou maior, no padrao do launcher do Enki,
  porque a Ishtar e um gerador como o Enki: toolbar com Gerar, Gerar
  amostras, Bench, Parar e Salvar config, configuracoes a esquerda
  com secoes (tipo, seed aleatoria, tamanho, tempo com
  animacao, elevacao e azimute do sol, genero de nuvem do ceu), campos que o tipo nao usa
  desabilitados ao vivo, preview ao vivo ao mudar parametro, abas
  Gerador, Amostras e Avancado, tabela de amostras com filtro,
  selecao, apagar com confirmacao e limpar antigos, console com
  fonte ajustavel e teto de linhas, barra de status com progresso,
  processo assincrono que nao trava a janela, config persistida em
  `ishtar.properties`, validacao do executavel antes de gerar e
  arrastar `.png` para dentro da janela.

## Geradores

- `tipo`: classifica por altura, umidade e inclinacao analitica de campo
  procedural proprio, ou direto dos campos reais do Enki com
  `gerar_campos`.
- `ceu`: atmosfera esferica de 6360 a 6420 km com espalhamento simples
  Rayleigh e Mie, ozonio triangular com pico em 25 km, sombra da Terra
  e nuvem volumetrica por genero, os 10 tipos selecionaveis mais
  sem-nuvem, com Worley3D, perfis plano, cumulo e Cb e fase
  Henyey-Greenstein dupla. Calculos trazidos por Mateus de
  especialistas consultados por ele, formulas e tabela em
  docs/CIENCIAS.md.
- `agua`: 20 ondas de gravidade com dispersao `omega^2 = g k tanh(k h)`,
  gradiente analitico, Fresnel de Schlick com `n = 1,333`, especular
  GGX e mapa de normais do mesmo gradiente, para a superficie 3D.
- `iluminacao`: cor do tipo com BRDF difusa de Lambert `albedo/pi`,
  energia conferida por integral na validacao.

Agua, tipo e iluminacao fecham nas bordas e repetem em tile, com
fechamento medido na validacao. O ceu e panorama.

## Campos do Enki

Contrato lido em `Enki-Open-WorldGenerator`, `src/terrain/mod.rs`,
struct `World`: grade `n` por `n`, `world` e `sea` em metros, `height`
em metros, `river`, `temp` e `humid` em 0..1, `mask` 1 dentro e 0
fora, indice `j*n+i`. `CamposEnki` e `gerar_campos` recebem os vetores
emprestados, sem copiar o `World`, e geram tipo ou tipo iluminado no
Fortran. Limiares de bioma sao escolha artistica declarada, para
ajustar contra o `biomes.rs` da Haruna.

O campo `water` do Enki nao entra na Ishtar, correcao de Mateus em
2026-12-28: agua apresentada e so dela, e `water` e apenas gabarito
de teste de quem chama. A regra da superficie, em
`superficie_agua` no Fortran a partir de `height`, `river`, `mask`,
mundo e mar: mar onde `height` abaixo do mar; lago em depressao
fechada achada por priority-flood sobre `height`, componente com
area entre 18000 m2 e 2,2 km2 na planicie ou 3,5 km2 acima de 120 m
e profundidade maxima de 70 m, sem sorteio; rio onde `river` passa
de 0,04, nivel `height + 0,5 + 2 river`, profundidade artistica
declarada. No mundo real seed 7 grade 768 do Enki, a superficie dela
tem 52329 celulas e a concordancia contra o gabarito `water` e
precisao 0,927, revocacao 0,964, acuracia 0,987 e IoU 0,896, medido
no EET. A diferenca e esperada: ela nao copia a hidrologia dele.

## Arvores geradas pelo Enki

O Enki gera o mundo e decide onde cada arvore nasce, com o
espalhamento, a aptidao e as tolerancias dele. A Ishtar recebe as
arvores prontas e so apresenta: marcador circular de copa sobre a
textura base, circulo cheio na cor da especie com borda mais escura,
raio pela escala da arvore e pelo tamanho da textura, fundo atenuado
quando pedido. Nenhuma logica de espalhamento, aptidao ou tolerancia
mora na Ishtar.

Contrato em `src/lib.rs`:

```rust
pub struct MarcaArvore {
    pub i: usize,              // celula no mundo, coluna
    pub j: usize,              // celula no mundo, linha
    pub especie: &'static str, // nome vindo do catalogo do Enki
    pub escala: f32,           // tamanho relativo da arvore
}
pub fn cor_copa(especie: &str) -> [u8; 3]
pub fn desenhar_arvores(base: Textura, marcas: &[MarcaArvore], atenuar_fundo: bool) -> Textura
```

`i` e `j` usam a mesma grade da textura base, indice
`j * largura + i`, como nos campos do Enki. `cor_copa` e a tabela de
apresentacao por nome: PineTree, BirchTree, BirchTree_Autumn,
CommonTree, PalmTree e Willow tem cor propria, especie desconhecida
cai numa cor padrao e aparece mesmo assim. Marca fora da textura e
recortada sem erro e escala invalida vale 1. Quem junta mundo,
textura e arvores no 3D e o EET, em etapa propria.

## Pacote de transmissao

Cabecalho little-endian de 52 bytes mais payload, versao 3 com genero de nuvem, no espirito do
protocolo binario v1 do Temenanki:

```
"ISHT" | versao u16 | tipo u8 | comprimido u8 | largura u32 | altura u32 |
semente i64 | tempo f32 | sol_elev f32 | sol_azim f32 |
tamanho_payload u32 | fnv1a64 do payload original u64 |
genero_nuvem i32 | payload
```

Payload cru e RGBA8. Payload comprimido, byte `comprimido` igual a 1, e
filtro Sub ou Up por linha mais LZ77, sem perda, com ida e volta exata
conferida no smoke. Em 512x512 o pacote cru tem 1.048.624 bytes e o
comprimido do ceu cumulus em 512x256 fica em 108.346 bytes, medido
abaixo.

## Como pluga no Temenanki-Server

Quando a Haruna separar o Temenanki-Server do Client, a Ishtar entra como
biblioteca do lado do servidor, dependencia de caminho como a biblioteca
do Enki ja e usada. Pedido de textura vira `Pedido` na fila, cache hit
responde sem recalcular, cache miss chama o Fortran uma vez e a resposta
viaja como pacote ao lado de `WORLD`, `CHUNK` e `PROPS`, com tipo de
mensagem novo a combinar com a Haruna. O formato acima e proposta desta
ferramenta, nao API existente do Temenanki.

## Build, validacao e uso

Um comando so:

```
./run.sh                compila, gera as amostras e abre a interface
./run.sh smoke          smoke completo, sem janela
./run.sh smoke-rapido   smoke curto, para maquina pequena
./run.sh hardware       relatorio do perfil de hardware
```

Perfil de hardware adaptativo CPU somente, pedido de Mateus em
2026-12-30: do Asus EeePC 701, Celeron M 900 MHz, 512 MiB, x86 de
32 bits e tela 800x480, ate ThinkPad P recente, com SPARC e
UltraSPARC cobertos no desenho. O perfil minimo aceita 800x480 e
512x512, cache de 8 MiB em bytes, uma thread, panorama de
astronomia 512x256 com uma vaga e amostras 256. O alto libera
4096x4096, cache de 256 MiB e ate 64 threads. Deteccao por
memoria, cgroup, tela e nucleos, com `--perfil`, `--threads`,
`--memoria-mb`, `--tela` e variaveis `ISHTAR_*` por cima. Sem
OpenMP o nucleo roda serial com o mesmo resultado, e sem Fortran
existe stub de diagnostico com status 99, sem fingir textura.
Tabela, contas de memoria, endian big-endian, 32 bits e o que
ainda nao foi provado em hardware real em
[docs/COMPATIBILIDADE.md](docs/COMPATIBILIDADE.md).

O `run.sh` detecta Rust, Java 17 ou maior e gfortran. Maquina
pequena, x86 de 32 bits e SPARC nunca baixam toolchain. Em
maquina comum sem gfortran nenhum, ele baixa uma toolchain
portatil para
`~/.cache/enuma-elish/toolchain`, sem sudo e sem tocar no sistema:
micromamba do micro.mamba.pm e gfortran do conda-forge, cerca de
200 MB de download no linux-64, uma vez so, reaproveitada depois e
compartilhada com o EET. Para mudar o lugar, aponte `ENUMA_TOOLCHAIN`
para outra pasta. Linux e macOS, x86_64 e arm64; no Windows, use WSL
ou instale o gfortran na mao. Rust e Java o script so detecta, nao
instala.

Caminho manual de reserva. Pre-requisitos: Rust, gfortran com OpenMP
e, para o preview, Java 17 ou maior. O build usa `-fwrapv` porque o
hash de ruido depende de overflow de inteiro com sinal definido.

```
cargo build --release
./validar.sh
./target/release/ishtar smoke
./target/release/ishtar amostras amostras
OMP_NUM_THREADS=1 ./target/release/ishtar bench
cd java && javac -d out IshtarPreview.java && java -cp out IshtarPreview ../target/release/ishtar ../amostras
```

Se o gfortran estiver fora do PATH, aponte `GFORTRAN` para o binario e
garanta `libgfortran` e `libgomp` no caminho de bibliotecas ao rodar.

## Validacao matematica, numeros reais

Saida de `./validar.sh` nesta maquina, tudo passou:

- Integral da fase Rayleigh igual a 1, erro 1,07e-14.
- Integral da fase Mie `g = 0,8` igual a 1, erro 7,77e-15.
- Massa de ar no zenite erro 2,88e-4, no horizonte 37,9196, monotona.
- Dispersao contra a formula, erro relativo maximo 2,23e-16. Limite raso
  erro 6,67e-7, limite fundo erro 1,12e-16.
- `F0` da agua 0,020373, Fresnel normal e rasante exatos no teste.
- Energia de Lambert com albedo 0,7 sai 0,7, erro 2,22e-16.
- Gradiente analitico do fBm contra diferenca central: erro cai de
  4,12 em `h = 1e-2` para 2,37e-10 em `h = 1e-7`, razao perto de 100 por
  decada, ordem 2 ate o piso de `real64`.
- Gradiente da altura erro 1,89e-9, gradiente da agua erro 1,42e-9 m/m.
- Tile do fBm fecha com diferenca 0, tile da agua com 4,62e-15 m.
- Radiancia do ceu finita e nao negativa, azul maior que verde maior que
  vermelho com sol alto.
- Densidades: solo rhoR igual rhoM igual 1 e rhoO 0, rhoR em 8 km igual
  exp(-1), ozonio pico 1 em 25 km e 0 em 40 km, erros 0.
- Integral da fase Henyey-Greenstein g igual 0,8 erro 1,44e-15, fase da
  nuvem erro 5,00e-15.
- Tau vertical RGB 0,0662, 0,1467 e 0,2760 contra integral analitica,
  erro relativo maximo 1,04e-6.
- Tabela de transmitancia contra integral direta, erro maximo 3,37e-3
  relativo no dominio de uso, tolerancia 5e-3.
- Sombra da Terra dia e noite, 10 generos com tabela, perfil zero nas
  bordas e positivo no meio, densidade zero fora da camada e entre 0 e
  1 dentro, violacoes 0.
- Convergencia do ceu sem nuvem contra N igual 256: N igual 32 erro
  relativo 9,60e-3. Nuvem cumulus contra 128 passos: 48 passos erro
  2,49e-3, 32 passos erro 5,08e-2 numa direcao, amostragem de ruido nao
  monotona.
- Zenite fisico RGB 0,0828, 0,1704 e 0,3592, azul maior que verde maior
  que vermelho. Por do sol fisico RGB 3,994, 1,513 e 0,222, razao R/B
  de 0,2304 de dia para 17,95 no por do sol.
- Smoke gera os 11 ceus, sem-nuvem mais 10 generos, 11 buffers
  distintos, genero conferido no pacote v3. Amostras dos 10 generos em
  512x256 geradas e olhadas uma a uma.
- Smoke com 66 checagens: quatro geradores, determinismo pratico por
  semente, cache, pacote, compressao ida e volta exata nos quatro,
  campos do Enki sinteticos com resposta conhecida, apresentacao das
  arvores do Enki com marcas sinteticas (pixels mudam, cor por especie
  conhecida e desconhecida, marca fora da textura nao quebra) e erros
  limpos.
- Amostras identicas byte a byte com 1 e 4 threads OpenMP nesta maquina.

## Desempenho antes e depois

Maquina: VM Linux x86_64, 4 nucleos visiveis de AMD EPYC 9D25, AVX2 e
AVX-512 disponiveis, cota de CPU compartilhada, gfortran 16.2.0 com
`-O3`, um thread, mediana de 5. Nao e o servidor final. No processador
de Mateus, single-core demora cerca do dobro desta VM, dito por ele,
entao multiplique os tempos por cerca de 2 para estimar la.

512x512, iteracao 1 em `f32` com diferenca finita contra iteracao 2 em
`real64` com fisica fechada e gradiente analitico:

| gerador | antes | depois | leitura |
| --- | --- | --- | --- |
| ceu | 25,38 ms | 71,68 ms | fisica de espalhamento em `real64` custa |
| agua | 62,55 ms | 76,58 ms | 20 ondas com dispersao, componentes precomputados |
| tipo | 82,34 ms | 54,64 ms | gradiente analitico ganha da diferenca finita |
| iluminacao | 146,50 ms | 56,30 ms | sem reavaliar altura, maior ganho |

Pacote comprimido em 512x512, com tempo de compressao medido:

| gerador | cru | comprimido | fracao | compressao |
| --- | --- | --- | --- | --- |
| ceu | 1.048.624 | 241.860 | 23,1% | 18,75 ms |
| agua | 1.048.624 | 383.400 | 36,6% | 20,49 ms |
| tipo | 1.048.624 | 571.817 | 54,5% | 23,01 ms |
| iluminacao | 1.048.624 | 740.287 | 70,6% | 27,43 ms |

Ceu fisico da iteracao 3, 512x256, um thread, mediana de 3 no bench
com a tabela de transmitancia ja montada no processo. Antes, ceu da
iteracao 2 no mesmo tamanho: 35,86 ms. A tabela monta uma vez por
processo, no servidor ela amortiza entre pedidos e o cache segura
repeticao.

| ceu | depois |
| --- | --- |
| sem-nuvem | 168,28 ms |
| cirrus | 375,03 ms |
| cirrocumulus | 1.168,05 ms |
| cirrostratus | 711,09 ms |
| altocumulus | 1.240,32 ms |
| altostratus | 831,47 ms |
| nimbostratus | 280,70 ms |
| stratocumulus | 1.689,46 ms |
| stratus | 705,88 ms |
| cumulus | 688,87 ms |
| cumulonimbus | 669,61 ms |

Custo honesto: panorama fisico com nuvem volumetrica custa de 5 a 47
vezes o ceu antigo neste tamanho, e no processador de Mateus cerca do
dobro disso em single-core. E geracao server-side com cache, nao por
quadro. Otimizacoes sem mudar formula: tabela de transmitancia,
transmitancia da vista acumulada na marcha, passos por genero e
quadratura de Simpson no tau ate o Sol, declarados em
docs/CIENCIAS.md.

OpenMP por linhas esta ligado e o resultado nao muda com o numero de
threads no teste feito. O ganho paralelo nesta VM e ruidoso por cota de
CPU compartilhada, entao nenhum speedup paralelo e prometido aqui. Meça
no servidor com `OMP_NUM_THREADS` variando.

## Forma da nuvem, algodao em vez de bolinha

Ajuste de 2026-12-28 a pedido de Mateus: o ruido G lia como
bolinhas porque Worley e celular e tinha peso 0,5 em escala
isotropica. A realizacao agora usa menos Worley por perfil,
anisotropia horizontal e vertical, deformacao de dominio e erosao
de borda, com media e contraste recalibrados para a cobertura da
tabela continuar valendo. Formulas dos especialistas intactas,
detalhe e variantes medidas em docs/CIENCIAS.md. Antes e depois
lado a lado em `amostras/comparacao-algodao.png`, cumulus,
cumulonimbus, altocumulus e stratocumulus regerados e olhados.
Custo medido no mesmo caminho, gerar cumulus 512x256 um thread
nesta VM AMD EPYC com AVX-512 disponivel e cota compartilhada:
986 ms antes, mediana de 3 em 1.167 ms depois, cerca de 18 por
cento a mais, geracao server-side com cache.

## Limites honestos

- Base auditavel, nao nivel Haruna. Ela provavelmente vai mudar limiares
  de bioma, espectro de ondas, exposicao e talvez o ceu inteiro.
- Ceu com espalhamento simples e ozonio, sem espalhamento multiplo da
  atmosfera. Adaptacoes de implementacao declaradas em
  `docs/CIENCIAS.md`: panorama equiretangular, tabela de
  transmitancia com erro medido, passos por genero, Simpson no tau do
  Sol, deriva da nuvem e realizacao do ruido.
- Cumulus e cumulonimbus mostram faixas horizontais suaves nas
  amostras, efeito da coordenada vertical do ruido com a tabela dada.
  Cirrus sai bem fino, quase so perto do Sol. Nimbostratus fecha o ceu
  quase uniforme, esperado do genero. Auditoria dos especialistas
  deveria olhar primeiro tabela de transmitancia, passos por genero e
  quadratura do tau ate o Sol.
- GPU desenhada e nao verificada, sem hardware nesta maquina.
- Compressao propria simples, pior que PNG ou zstd de verdade. Serve
  para o pacote nao viajar cru enquanto o formato final nao fecha.
- Interface de gerador compilada com JDK 27 e conferida headless
  gerando os quatro tipos pelo comando `gerar`, ceu com genero
  cumulus. Janela Swing nao foi aberta na maquina de medicao, que nao
  tem display.
- Campos do Enki conferidos com grade sintetica de resposta conhecida,
  nao com um `World` real gerado pelo Enki.
- Apresentacao de arvores conferida com marcas sinteticas no smoke,
  nao com arvores reais vindas do Enki. O marcador e circulo 2D de
  copa sobre a textura, nao a arvore 3D: juntar e mostrar no 3D e
  trabalho do EET.

## Raios, sombra e fluxo 0.5.0

Sol esferico por latitude e dia do ano declarados, sombra de
montanha por varredura de horizonte com curvatura da Terra,
sombra de copas esfericas com transmitancia de folhagem e
buckets de chunk, primitivas de raio validadas e fluxo por aguas
rasas bem balanceadas com Rusanov, reconstrucao hidrostatica,
CFL 0,4 e mapa de Manning por leito. Equacoes de especialista
anonimo trazidas por Mateus, credito generico, detalhe e numeros
em `docs/CIENCIAS.md`. Criterios dele executados aqui: lago
parado 10^4 passos v_max 4,17e-15, massa relativa zero, CFL
maximo 0,8, caustica plana exata, bloqueio opaco zero exato,
nuvem tau 50 abaixo de 1e-20. Pergunta aberta para a Haruna:
nivel de precisao exigido e o que sera avaliado.

Apresentacao artistica do ceu, camada declarada sobre a fisica a
pedido de Mateus por dica de amigo dele: saturacao e contraste
exagerados, azul mais vivo, sol amarelo e vermelho fortes no
nascer e por, gradiente colorido estilo No Game No Life, padrao
ligado e desligavel com `ISHTAR_CEU_FISICO=1`. Fisica e radiancia
validada nao mudam; o exagero entra depois do mapeamento de cor.
Amostras antes e depois no EET, `amostras/ceu-17h-antes.png` e
`amostras/ceu-17h-depois.png`.

## Vazao visivel e quedas 0.6.0

Correcao de Mateus: movimento e vazao visivel, dinamicidade, agua
se movendo e goticulas em quedas dagua. O nucleo detecta a borda
de queda no Fortran, nivel caindo mais que max(2 m, 0,25 celula)
ao longo do fluxo para agua mais baixa, montante ate 12 m, vazao
Q = max(u.d, 0,15) min(h, 3 m) celula em m3/s. Goticula balistica
p = p0 + v0 t + (0, -g/2, 0) t^2 com g 9,81 e tempo de impacto
analitico ficam como referencia validada; quem apresenta avalia a
mesma equacao por instancia na GPU. Validacao: degrau de 10 m
detectado nas 32 celulas da borda, impacto em 1,428 s e y final
exato, erro 2,0e-15. Quem mostra e o EET, lamina, goticulas e
espuma no pe, com teto e LOD declarados la.

## Hibrido de agua 0.7.0

Equacoes do grupo de especialistas anonimos trazidas por Mateus:
cada fenomeno com o metodo mais barato que o representa bem,
trocando massa com a mesma grade de aguas rasas. Rio na grade com
Manning e normais em duas fases no desenho, lago com Gerstner
dimensionado por Hs = 0,0016 U sqrt(F/g) e
Tp = 0,286 (U/g) (g F/U^2)^(1/3), queda em particulas
Np = rho q dz dt / mp com arrasto e nevoa de gota pequena, espuma
nascendo no impacto e decaindo exp(-t/tau_f). Funcoes
`onda_vento_hs`, `onda_vento_tp` e `particulas_da_vazao` no
Fortran. Validacao: vento de 3 m/s e pista de 500 m da Hs de
0,0343 m e Tp de 0,7146 s, os cerca de 3 cm e 0,7 s deles; vazao
de 2 m2/s por 10 m em 0,1 s gera 4000 particulas de 0,5 kg e
massa grade mais particulas mais saidas fecha com erro zero.
Simplificacao principal declarada: Gerstner e normais nao empurram
a agua; interacao de onda com margem ou objeto pediria Boussinesq.
SPH so em close, custo maior, fora por ora.

## Tempo atmosferico 0.8.0

Decisao de Mateus com amigos especialistas em 2026-12-29, credito
generico: cada genero vira candidato, o tempo atmosferico decide
quanto cada um aparece e o vento decide para onde vai. Genero
manual continua existindo; o genero `tempo` junta os candidatos
coexistindo, integrados de cima para baixo sobre o mesmo fundo.

Entrada declarada: temperatura em graus C, umidade relativa
baixa, media e alta, gradiente termico por camada em K/km, CAPE,
subida do ar, inversao e vento por camada em m/s. Presets
`convectivo`, `tempestade`, `frente`, `cirrus` e `limpo`, com
sobrescrita por `--temp`, `--ur-baixa`, `--ur-media`, `--ur-alta`,
`--cape`, `--subida` e `--dt-sim`. Ponto de orvalho de Magnus,
base convectiva zLCL = 125 (T - Td), cobertura base
Cbase = 1 - sqrt((1-UR)/(1-URc)) com URc 0,8 embaixo e 0,7 no
meio e em cima, limiares por genero como passados, para calibrar.
Cu e Cb nascem em zLCL. Transicao suave
C = C + (Calvo - C) (1 - exp(-dt/tau)), tau Cu 10 min, Cb 30 min,
Ci 1 h e estratos 2 h. Movimento acumula o vento da altura da
camada, off = off + V(z) dt, nunca V t, e a forma anda com
t/(4 tau) na coordenada vertical do ruido. Cauda do cirrus pelo
cisalhamento com queda de cristal a 0,5 m/s.

Ajustes visuais da mesma rodada: jitter de rand por direcao no
inicio do raio contra listra no cumulus, oitavas de fBm menores
que a pegada do pixel fora e peso do Worley caindo com a distancia
contra pontilhado no horizonte, stratocumulus com mais peso de
1-Worley, contraste proprio e cobertura alvo limitada a 0,7 para
quebrar em rolos em vez de ler como stratus.

Validacao: orvalho T30 UR 0,5 da 18,441 graus e zLCL de 1444,9 m,
Cbase zero no limiar e 1 saturado, transicao em um tau da 0,632,
deslocamento acumulado com vento variavel de 6,0 km onde V final
vezes t daria zero, convectivo com Cu 0,325 e Ci 0,087
coexistindo, frente com St, Sc e Ns em 0,613, As em 0,592 e Cs em
0,293. Tempos nesta VM, 512x256: convectivo 722 ms, frente
1,33 s, tempestade 1,39 s, cirrus 281 ms, limpo 186 ms.
Preview 192x96 de frente em 197 ms e panorama 1024x512
convectivo em 2,26 s, uma vez por chave de cache. Amostras em
`amostras/tempo-atm/`, antes e depois de cumulus, stratocumulus e
cirrus mais os cinco cenarios, olhadas uma a uma.

Limites: limiares sao iniciais para calibrar com os amigos, topo
de Cu e Cb e aproximacao declarada por zLCL e CAPE sem sondagem
completa, tau_s do Sol e so do proprio genero sem sombra de um
genero sobre outro, e a apresentacao artistica satura o azul
sobre o stratocumulus fisico cinza. Perguntas de calibracao:
limiar de subida e de gradiente por camada, CAPE minimo do Cb e
cobertura alvo dele, pista e vento por camada vindos do servidor
ou do mundo, e topo convectivo por parcela com sondagem.

## Granulacao, topo convectivo e calibracao 0.9.0

Correcoes trazidas por Mateus em 2026-12-29 dos amigos
especialistas, credito generico sem identificar ninguem.
Ceu em resolucao cheia, cache, LOD e voo da Haruna
preservados: nada disso foi mexido.

Granulacao perto do Sol, atacada primeiro. O rand por
direcao saiu e entrou jitter azul deterministico por pixel,
`jitter = frac(azul(pixel) + 0,618034 quadro)`, com
`azul(pixel)` por gradiente entrelacado de Jimenez, espectro
azul aproximado sem tabela. O panorama e estatico e fica em
cache, sem quadro seguinte nem reprojecao viavel, entao a
acumulacao temporal virou o equivalente deterministico por
multiplas amostras com a mesma sequencia, na mesma media
corrida `L = L_ant + (L_novo - L_ant)/N`: N igual a 8 com
mu maior ou igual a 0,90 e N igual a 12 com mu maior ou
igual a 0,97, teto dentro da faixa de 8 a 16 para nao
borrar nuvem em movimento num uso por quadro futuro. Fora
da regiao acumulada a amplitude do jitter cai em rampa para
0,15 do passo entre mu 0,8 e 0,9, porque amostra unica com
jitter de passo inteiro ditheriza o panorama em xadrez,
medido na amostra. Fase por ordem de espalhamento com
`g_n = 0,8 * 0,5^n`, pesos 0,7 e 0,3 mantidos e lobulo
traseiro isotropizando na mesma razao, integral 1 em cada
ordem e pico em mu igual a 1 caindo de 2,517 para 0,232 e
0,124. Passos em direcao ao Sol adaptativos: um quarto a
mais entre mu 0,8 e 0,9, tres quartos dos passos por
amostra dentro da acumulacao, e o tau ate o Sol com dois
subsegmentos de Simpson em todo o ceu e tres com mu maior
ou igual a 0,97. Um Simpson so superestimava o tau e
escurecia a nuvem, medido como circulo de fronteira quando
a subdivisao so valia perto do Sol.

Medida de granulacao, mesmo cenario e mesma resolucao
antes e depois: preset tempestade, semente 7, 512x256, sol
elevacao 0,5 e azimute 0,7, modo fisico sem apresentacao
artistica para nao saturar. Metrica: luminancia em
[0,1], regiao mu maior ou igual a 0,90 com 4919 pixels,
energia de alta frequencia como media do quadrado do
laplaciano discreto e diferenca media para vizinho direito
e de baixo. Antes laplaciano ao quadrado medio 0,013280 e
diferenca de vizinho 0,023946. Depois 0,001698 e 0,013519,
queda de 87 por cento e 44 por cento. Com apresentacao
artistica, laplaciano ao quadrado medio de 0,014111 para
0,001488. Amostras antes e depois olhadas uma a uma em
`amostras/tempo-atm/tempestade-sol-antes.png`,
`tempestade-sol-depois.png`, `tempestade-sol-fisico-antes.png`
e `tempestade-sol-fisico-depois.png`, mais os cinco presets
regenerados em `ceu-convectivo.png`, `ceu-tempestade.png`,
`ceu-frente.png`, `ceu-cirrus.png` e `ceu-limpo.png`.

Tempos de ceu por preset, 512x256, um thread OpenMP nesta
VM, mediana de 3, mesmo cenario da medida. Antes:
convectivo 1025 ms, tempestade 1993 ms, frente 1971 ms,
cirrus 381 ms, limpo 221 ms. Depois: convectivo 1487 ms,
tempestade 2995 ms, frente 3934 ms, cirrus 483 ms, limpo
227 ms. O custo sobe onde ha nuvem, pela acumulacao perto
do Sol e pelo tau subdividido, e fica uma vez por chave de
cache: repeticao continua vindo do cache sem recalcular.
Fase por ordem e tau do observador sairam do laco de
passos para segurar o que dava.

Topo de Cu e Cb pelo perfil simples dos especialistas, z
em km: `Tamb(z) = Ts - Gamma z`, parcela a 9,8 K/km ate o
zLCL e 6 K/km acima, 6 K/km medio aproximado declarado.
Cruzamento fechado
`z_topo = zLCL + (9,8 - Gamma) zLCL / (6 - Gamma)` para
Gamma menor que 6, com o excesso da parcela no zLCL como
hipotese declarada do perfil simples para auditoria. Gamma
maior ou igual a 6 a parcela nunca para e o topo bate no
limite: inversao quando houver altura dela, ou tropopausa
perto de 15 km nos tropicos para o Cb. Cu fica limitado ao
topo da tabela do genero, 2,5 km. Gamma usado e o da
camada media. A inversao de entrada ainda e sim ou nao sem
altura, entao nao limita topo aqui. CAPE continua
decidindo se o Cb e candidato, nao mais o topo. Casos
analiticos na validacao: Gamma 4 e zLCL 1 km da topo de
3,9 km, Gamma 5 e zLCL 0,5 km da 2,9 km, Gamma 7,5 bate no
teto de 15 km, inversao a 3 km limita o cruzamento de
3,9 km, zLCL de 16 km acima do teto devolve 15 km sem topo
absurdo.

Calibracao METAR pronta em `ferramentas/calibracao_metar.py`,
Python so com biblioteca padrao, lendo CSV parseado ou
METAR bruto, derivando UR por Magnus, zLCL e cobertura
alvo em oitavos, ajustando URc e limiares so no conjunto de
ajuste e reportando erro na conferencia separada. Exemplo
marcado como exemplo em `ferramentas/metar_exemplo.csv`,
sem observacao inventada. Dados reais copiados so o
necessario em `dados/metar/`, com procedencia: Iowa
Environmental Mesonet, SBKP Viracopos Campinas SP,
2026-12-18 a 2026-12-28 UTC, 281 observacoes, ajuste de
2026-12-18 a 2026-12-23 com 153 e conferencia de
2026-12-24 a 2026-12-28 com 128, dias distintos sem
vazamento. Resultado: cobertura total com URc atual 0,80
tem MAE 0,358 no ajuste e 0,238 na conferencia, e o URc
ajustado de 0,30 piora a conferencia para 0,335, entao nao
promove. Cobertura baixa abaixo de 2 km com URc atual tem
MAE 0,319 e 0,225, e o candidato ajustado de 0,91 baixa
para 0,282 e 0,202, candidato para os especialistas
decidirem, nao promovido sozinho. Limiar de UR para teto
BKN ou OVC ajustado em 0,63 piora a acuracia balanceada da
conferencia de 0,621 para 0,574. Regra de superficie para
CB ou TCU fica perto do acaso, 0,500 e 0,514 de acuracia
balanceada. Base da primeira camada contra zLCL com
coeficiente 125 m por grau tem MAE de 405 m no ajuste e
474 m na conferencia, e o coeficiente ajustado de 135,6
piora os dois. Limite: um aeroporto em 11 dias de verao
convectivo, METAR de superficie nao calibra URc medio e
alto, Gamma, CAPE, subida nem inversao, e limiar inicial
continua inicial ate sondagem ou serie maior.

Validacao Fortran com 62 checagens, smoke da Ishtar e do
EET, Java compilando. Janela e quadro 3D nao verificados
nesta VM, sem display nem GPU: a prova e compilacao,
smoke, validacao e amostras offscreen olhadas uma a uma.

## Astronomia 0.10.0

Receita trazida por Mateus em 2026-12-29 de amigos
especialistas, credito generico sem identificar ninguem.
Exagero artistico declarado sobre a fisica, preset de ceu
colorido existente preservado por cima. Sem astronomia no
pedido, o ceu e o de antes, um sol pela elevacao e azimute.

Orbitas de Kepler configuraveis do planeta e de ate 4 sois em
torno do baricentro e de ate 4 luas em torno do planeta,
rotacao 2 pi t/Tdia com inclinacao de eixo e latitude. Varios
sois somam na atmosfera e na nuvem, cada um com direcao, cor de
Planck em 610, 550 e 465 nm e intensidade E proporcional a
L/r^2. Luas esferas iluminadas L = albedo/pi soma E max(0, N.s),
com fase, eclipse de discos descontando o sol e sombra do
planeta. Estrelas 9000 uniformes, m = 6,5 + 2 log10(rand),
fluxo 10^(-0,4 m), temperatura de 3000 a 30000 K maioria fria.
Galaxia rho = exp(-r/2,6) exp(-|z|/0,3) com bracos de passo
13 graus e poeira exp(-tau), nebulosa volumetrica com cores de
hidrogenio, oxigenio e reflexao, tudo em panorama inercial em
cache de quatro entradas. Composicao L = Lceu + Tatm Tnuvem
Lastros atras da atmosfera e da nuvem existentes, fundo
sumindo de dia por exposicao. Equacoes, adaptacoes e limites
em docs/CIENCIAS.md.

API Rust para o EET consumir: `Astronomia` com `Orbita`,
`SolAstro` e `LuaAstro` configuraveis, `Astronomia::preset`
com `noite-limpa`, `dois-sois`, `lua-cheia`, `galaxia` e
`por-do-sol-lua`, campo `astronomia` no `Pedido` entrando na
chave completa do cache, `definir_astronomia` devolvendo
`EstadoAstronomia` com direcao, elevacao, azimute, distancia,
intensidade ja descontado o eclipse, cor, raio angular, fase e
sombra de cada corpo, mais `cache_panorama_astros`. CLI:
`gerar --astronomia preset` com sobrescrita `--astro-t`,
`--astro-fase`, `--astro-lat` e ganhos do fundo, `astronomia
--preset nome` imprimindo o estado da efemeride sem
renderizar, `astronomia-presets` para a interface e
`amostras-astronomia` gerando as quatro amostras com tempos e
cache medidos. Interface Java com secao de astronomia, combo de
preset, sobrescrita de tempo e fase e sliders do sol
desabilitados quando a efemeride manda no ceu. Janela nao
aberta nesta VM, sem display: compilacao com JDK 27 e headless
conferidos.

Amostras em `amostras/astronomia/`, 1024x512, olhadas uma a
uma: noite limpa com lua em quarto e faixa da galaxia,
por do sol com lua em cirrus, dois sois em cirrus com os dois
discos no brilho e galaxia com faixa diagonal e nebulosas.
Validacao Fortran com 14 checagens novas de astronomia, Kepler
circular e excentrico com residuo abaixo de 1e-12, fase cheia
nova e quarto, eclipse de discos contra area conhecida,
magnitude razao 100 em 5 magnitudes, Planck a 3000, 5778 e
30000 K, dia escondendo estrela por exposicao, composicao com
nuvem opaca zerando os astros e eclipse integrado de 94,3 por
cento com intensidade caindo junto. Smoke com presets,
separacao dos dois sois de 0,206 rad, lua cheia fase 0,965,
cache do panorama e nuvem opaca escondendo os astros com
diferenca maxima de 3 em 255 nas bordas da camada.

Cores fortes, claras e chamativas a pedido de Mateus em
2026-12-29, rindo, para a Haruna ficar feliz: saturacao e
contraste altos na apresentacao do ceu todo, azul vivo, sol
amarelo e vermelho fortes no nascer e por, galaxia e nebulosa
coloridas e lua clara, tudo apresentacao declarada sobre a
fisica sem lavar numero validado. ISHTAR_CEU_FISICO=1 desliga
o exagero inteiro, inclusive disco no raio real, cor de Planck
pura e fundo atenuado, conferido na amostra fisica da galaxia
contra a artistica.

Tempos nesta VM, um thread OpenMP, amostras 1024x512:
noite limpa 1,24 s, por do sol com lua em cirrus 2,95 s, dois
sois em cirrus 3,90 s e galaxia 1,35 s, primeira geracao de
cada preset pagando o panorama inercial do fundo. Repeticao
pelo cache do mecanismo em 0,17 ms e galaxia com fase girada
em 644 ms vindo do cache do panorama, sem refazer a
integracao do fundo. Hashes das amostras iguais com 1 e 4
threads OpenMP nesta maquina.

Limites: orbitas de dois corpos sem perturbacao, lua nao
ilumina nuvem nem terreno, estrela sem atenuacao da poeira da
galaxia, escala dos discos e ganhos do fundo sao exagero
declarado para a Haruna e os amigos calibrarem, e o estado da
astronomia mora no nucleo como o tempo atmosferico, entao
gerar e serial pelo mecanismo.

## Barra de progresso sem piscar 0.11.1

Mesma correcao do EET, relatada por Mateus em 2026-12-29: a
interface da Ishtar tinha o mesmo padrao, cada geracao ligando
a barra indeterminada e o fim zerando valor e texto, com o
timer de animacao de 900 ms religando em seguida. Entrou a
mesma maquina de estados FluxoProgresso: tarefa com identidade,
fracao monotonica, pintura em lote a cada 100 ms, linhas de
progresso coalescidas e conclusao com graca de 1100 ms quando
a animacao esta ligada, maior que o periodo do timer, para o
quadro seguinte cancelar a conclusao sem piscar. Interface
compilada com JDK 21 nesta VM; janela nao aberta aqui, sem
display.

## Cache por balde de tempo 0.11.2

Correcao do relogio do simulador relatado por Mateus em
2026-12-29, velocidade 86400 e nuvem parada as 12h: a parte da
Ishtar e a chave do cache do mecanismo. TempoAtmosferico ganhou
estado_s, segundos simulados ja aplicados ao estado do nucleo
por quem mantem o relogio, e a chave usa o estado em balde de
60 s simulados. Sem isso, ou o cache devolvia o ceu anterior com
a nuvem ja deslocada pelo vento, ou cada pedido acelerado era
uma entrada nova. Sol entra na chave em balde de 0,25 grau,
tempo de animacao em balde de 0,05 s e astronomia com t em
balde de 1 min simulado e fase em 1/1440 de volta, tudo
declarado. O cache do mecanismo ganhou teto de 128 texturas,
despejando tudo ao passar, igual ao cache de sombra do EET:
relogio acelerado nao cresce a memoria a sessao inteira. Smoke
confere acerto dentro do balde, ceu novo com estado avancado
1 h simulada e o teto com 200 pedidos.

## Texturas de material 0.12.0

Pedido de Mateus em 2026-12-29: faltavam texturas, grama,
arvores, pedra e demais superficies. Material procedural no
Fortran, nove superficies: grama, terra, areia, pedra, rocha,
neve, tronco, copa e folha. Cada uma com cor e normal, tile
periodico fechando nas bordas, tres escalas de ruido com
deformacao de dominio contra gradificacao, padrao proprio
(fios de grama, torroes, ondulacao de areia, placas e
rachaduras de pedra, estratos de rocha, cristais de neve,
casca vertical, aglomerados de copa, nervura de folha) e cor
forte clara declarada para a Haruna. Normal derivada do campo
de altura do material, unitaria, conferida no smoke.

Terreno dos campos do Enki deixou de ser cor chapada por
bioma: pesos suaves por altitude, inclinacao, temperatura e
umidade escolhem os dois materiais dominantes entre grama,
terra, areia, pedra, rocha e neve, amostrados nas coordenadas
do mundo em metros, tile de 24 m, com LOD de longe misturando
para a cor media do material quando a celula cresce, sem ruido
de mapa em grade 8100. Gradiente do detalhe perturba a normal
da iluminacao. Marcador de arvore 2D virou copa texturizada
com aglomerados, grao, borda irregular e tronco curto, centro
mantendo a cor da especie.

CLI: `ishtar material --material grama --seed 7 --lado 512
--escala 8 --out amostras/materiais`, ou `--material todos`.
Amostras olhadas em `amostras/materiais`, cor e normal dos
nove. API Rust: `Material`, `gerar_material`,
`definir_nucleos` e `nucleos_atual`, limite de OpenMP para
quem escolhe fracao de nucleos no EET.

Validacao: tile periodico exato no campo Fortran, cor e
altura em faixa, normal unitaria, variancia por material,
determinismo e limite de nucleos 1 e 2 no smoke.

Alfa da folha 0.12.1: o material folha ganhou alfa no canal
A, zero no vao entre celulas e um dentro da folha, para o
recorte da folhagem no 3D do EET sem apagar a folha do modelo
da Haruna. Os outros oito materiais seguem opacos.

## Detalhe por posicao, tile e agua em duas escalas 0.13.0

`detalhe_mundo` deriva detalhe miudo do hash da posicao em
metros, para detalhe e fundo quebrarem igual dos dois lados da
borda da regiao. `chave_tile` alinha o tile a grade, para
regerar so o tocado. `AguaDuasEscalas` mantem o campo
cientifico do Fortran mandando, com lamina no labio e
particula no poco como efeito local desligavel por distancia.

Ideias reimplementadas do Ravine (MIT) e do Space3d
(Apache-2.0), sem codigo deles. Avisos de origem ficam aqui e
no commit que introduziu cada trecho.

## Compatibilidade de hardware 0.14.0

Pedido de Mateus em 2026-12-30: CPU somente do EeePC 701 ao
ThinkPad P, SPARC e UltraSPARC cobertos. Entrou perfil adaptativo
minimo, baixo, equilibrado e alto com teto de resolucao, cache em
bytes, threads, panorama e amostras por perfil, CLI e ambiente
para declarar a maquina, comando hardware e smoke-rapido. Build
sonda OpenMP por compilador e cai para serial sem ele, stub sem
Fortran so para diagnostico, alvo i686 preso em pentium-m, contas
checadas para 32 bits, byte RGBA sem depender de overflow e PNG
escrito em fluxo. Interface Java cabe em 800x480 com heap pelo
perfil. Detalhe e limites honestos em
[docs/COMPATIBILIDADE.md](docs/COMPATIBILIDADE.md).

## Compressao com memoria fixa 0.14.1

Repasse pedido por Mateus em 2026-12-30. A cadeia hash do LZ77
guardava uma posicao u32 por byte filtrado, 4 bytes auxiliares
por byte, mesmo com janela util de 65535 bytes. Agora as
ligacoes vivem num anel fixo de 65536 posicoes, 256 KiB no
maximo, independente do tamanho da textura, e a saida
comprimida continua a mesma porque candidato fora da janela ja
era descartado. A descompressao tambem recusa expansao alem do
tamanho esperado antes de crescer o buffer. Smoke confere ida e
volta exata alem da janela e a recusa de expansao.

## Licenca

AGPL v3, como o Enki e o Temenanki. Ver `LICENSE`.
