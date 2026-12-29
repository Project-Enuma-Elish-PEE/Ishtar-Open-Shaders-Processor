# Ishtar, notas de ciencia da iteracao 3

Base auditavel para Mateus completar e para a Haruna revisar e mudar.
Nao e nivel Haruna e nao promete ser. Cada constante fisica tem origem
citada ou esta marcada como escolha artistica.

## Politica de entropia

Correcao da Haruna via Mateus em 2026-12-28: o shader roda so no
servidor e pode ser entropico, nao precisa ser bit a bit preciso como
o gerador de mundo Enki. Placa de video tambem e liberada.

Onde a entropia e aceita:

- Bits do pixel entre CPU, GPU, compiladores e arquiteturas. A semente
  da reprodutibilidade pratica na mesma maquina e no mesmo build,
  util para cache e teste, sem promessa entre plataformas.
- Ordem de soma em paralelo e aproximacoes de funcao transcendente
  em caminho GPU futuro, desde que a validacao matematica continue
  passando dentro das tolerancias declaradas.

Onde a entropia nao e aceita:

- Cache: chave completa do pedido, acerto devolve os mesmos bytes.
- Pacote e hash: exatos sobre os bytes produzidos. Compressao sem
  perda, ida e volta conferida byte a byte no smoke.
- Fisica com conta fechada: fase normalizada, dispersao, Fresnel e
  energia de Lambert tem teste contra solucao conhecida.

GPU: caminho opcional desenhado, nao verificado. A maquina de medicao
desta iteracao nao tem GPU nem ferramenta de shader, entao nenhum
numero de GPU e declarado. O desenho e manter a C ABI e o pacote, com
o nucleo Fortran CPU como referencia e um backend GPU atras da mesma
fronteira quando houver hardware para medir.

## Precisao e derivadas

Tudo em `real64` no nucleo. A ABI continua recebendo `f32` de tempo e
sol por compatibilidade e converte na entrada. Hash de ruido 2D usa 53 bits, exatos em `real64`. O ruido 3D da nuvem usa hash inteiro de 32 bits com overflow definido por `-fwrapv`, escolha de desempenho declarada.

Interpolacao quintica de Perlin, C2 nas bordas da celula:

```
s(t) = 6t^5 - 15t^4 + 10t^3
s'(t) = 30t^2(t-1)^2
```

Ruido de valor periodico e fBm devolvem valor e gradiente analitico
pela regra da cadeia. Troca documentada: antes tipo, agua e
iluminacao usavam diferenca finita e reavaliavam o campo de altura
varias vezes por pixel. Agora `cor_do_tipo` devolve altura e gradiente
e a iluminacao reutiliza. A validacao mede o gradiente analitico
contra diferenca central com convergencia de ordem 2 ate o piso de
arredondamento de `real64`.

Correcao de escala achada pela validacao: o fBm antigo amostava uma
celula so do periodo declarado e nao fechava tile. Agora o periodo e
o numero de ciclos no dominio e o fechamento e exato no teste.

## Ceu fisico e nuvem volumetrica

Origem: calculos trazidos por Mateus de especialistas consultados por
ele, sem identificacao, incorporados na iteracao 3. As formulas abaixo
sao as deles. Adaptacoes de implementacao estao declaradas no fim da
secao, para auditoria.

Geometria esferica, distancias em km:

```
R = 6360, Ra = 6420, observador O = (0, R + 0,6, 0)
b = O . d, tmax = -b + sqrt(b^2 - (|O|^2 - Ra^2))
P(t) = O + t d, h = |P| - R
```

Densidades relativas e coeficientes de extincao e espalhamento em
1/km, canais RGB:

```
rhoR = exp(-h/8), rhoM = exp(-h/1,2), rhoO = max(0, 1 - |h-25|/15)
betaR = (5,802; 13,558; 33,100) x 10^-3
betaM_esp = 3,996 x 10^-3, betaM_ext = 8,396 x 10^-3
betaO = (0,650; 1,881; 0,085) x 10^-3, g = 0,8
mu = d . s
PR = 3/(16 pi) (1 + mu^2)
PM = 3/(8 pi) (1-g^2)(1+mu^2) / ((2+g^2)(1+g^2-2g mu)^1,5)
Tatm(A,B) = exp(-integral de betaR rhoR + betaM_ext rhoM + betaO rhoO ds)
V = 0 se P.s < 0 e (P.s)^2 > |P|^2 - R^2, senao 1   (sombra da Terra)
Lceu = E soma Tatm(O,Pk) Tatm(Pk,Sol) V (betaR rhoR PR + betaM_esp rhoM PM) ds
N = 32 passos, E = 20
```

Nuvem volumetrica por genero. Suavizacao cubica
`S(a,b,x) = t^2 (3-2t)` com `t` clampado, fBm de 5 oitavas com pesos
`0,5^(n+1)` normalizado por `0,96875`, camada esferica entre `zb` e
`zt`, `u = (h-zb)/(zt-zb)`, coordenadas de ruido
`q = (x/Lx, h/Ly, z/Lz)`:

```
E:  n = fbm(q)
G:  n = 0,5 fbm(q) + 0,5 (1 - Worley3D(q))
Fb: n = fbm(qx + 2 fbm(0,5 q), qy, qz)^2
perfil plano:  P = S(0; 0,1; u) (1 - S(0,9; 1; u))
perfil cumulo: P = S(0; 0,07; u) (1 - S(0,2; 1; u))
perfil Cb:     P = S(0; 0,05; u) (1 - S(0,9; 1; u)), C(u) = C (1 + 0,8 S(0,7; 0,9; u))
rho = clamp((n - (1-C))/C, 0, 1) P, sigma_ext = sigma rho
```

Tabela dos 10 generos, `zb` e `zt` em km, `sigma` em 1/km, `C`
cobertura, `L` escala do ruido em km:

| genero | zb a zt | sigma | C | Lx, Ly, Lz | ruido | perfil |
| --- | --- | --- | --- | --- | --- | --- |
| cirrus | 8 a 9 | 0,3 | 0,4 | 12; 0,5; 1,5 | Fb | plano |
| cirrocumulus | 7 a 7,3 | 1 | 0,5 | 0,4; 0,3; 0,4 | G | plano |
| cirrostratus | 7 a 9 | 0,2 | 0,9 | 20; 1; 20 | E | plano |
| altocumulus | 4 a 4,4 | 10 | 0,5 | 1; 0,4; 1 | G | plano |
| altostratus | 3 a 5 | 5 | 0,95 | 15; 1; 15 | E | plano |
| nimbostratus | 1 a 4 | 30 | 1,0 | 10; 1,5; 10 | E | plano |
| stratocumulus | 1 a 1,5 | 25 | 0,7 | 2; 0,5; 2 | G | plano |
| stratus | 0,3 a 0,7 | 20 | 1,0 | 6; 0,4; 6 | E | plano |
| cumulus | 1 a 2,5 | 40 | 0,35 | 1,2; 1; 1,2 | G | cumulo |
| cumulonimbus | 1 a 12 | 60 | 0,3 | 6; 4; 6 | G | Cb |

Fase e iluminacao da nuvem:

```
HG(g) = (1-g^2) / (4 pi (1+g^2-2g mu)^1,5)
Pn_n = 0,7 HG(0,8 * 0,5^n) + 0,3 HG(-0,3 * 0,5^n), ordem n
tau_s = integral de sigma_ext do ponto ate o Sol
luz = E Tatm(P,Sol) V soma n=0..2 de 0,5^n Pn exp(-0,5^n tau_s)
amb = Lzenite (0,5 + 0,5 u)
Ln acumula Tn Tatm(O,P) (luz + amb) (1-a), a = exp(-sigma_ext ds)
L = Ln + Tn Lceu, Cor = 1 - exp(-L), pixel = 255 Cor^(1/2,2)
```

Adaptacoes declaradas, sem mudar formula:

- Panorama equiretangular 2:1 no lugar do enquadramento de camera dos
  calculos, porque o EET injeta o ceu no pipeline do Enki via
  `ENKI_SKY`, convencao lida em `sky.wgsl` dela: `u = atan2(z,x)/(2 pi)
  + 0,5`, `v = acos(y)/pi`. A direcao do raio e do Sol generaliza por
  azimute e elevacao. A origem do azimute gira em relacao ao
  enquadramento original, as formulas por direcao sao invariantes a
  essa rotacao.
- Transmitancia do Sol por tabela pre-calculada uma vez por processo,
  grade 97 alturas por 257 valores de mu, integral direta de 32 passos
  na construcao, interpolacao bilinear. Erro maximo medido contra
  integral direta de 256 passos: 3,37e-3 relativo no dominio de uso,
  fora da sombra da Terra. E o pre-calculo que segura o custo.
- Transmitancia da vista acumulada passo a passo na marcha do ceu, em
  vez de integral separada por amostra.
- Passos de nuvem por genero, de 16 a 32, declarados no codigo.
  Convergencia medida no cumulus contra 128 passos.
- `tau_s` por quadratura de Simpson por segmento da camada,
  reaproveitando a densidade do ponto, duas avaliacoes novas por
  segmento.
- Observador dentro da camada, caso do stratus com base em 0,3 km e
  observador em 0,6 km: a marcha usa os segmentos do raio dentro da
  casca esferica da camada, generalizacao geometrica da integral.
- Deriva da nuvem com o tempo de 0,01 km/s no eixo x, apresentacao.
- Silhueta de morros periodica no azimute para nao rasgar a emenda do
  panorama, preto abaixo do limiar, como nos calculos.
- Ruido de valor trilinear e Worley com tres deslocamentos derivados
  de um hash por celula. A realizacao do ruido e escolha de
  implementacao, as formulas de combinacao sao as dos calculos.
- Forma de algodao no ruido G, ajuste de 2026-12-28 a pedido de
  Mateus, que leu a amostra como bolinhas e nao algodao espatifado.
  Diagnostico: Worley e celular, com peso 0,5 e escala isotropica
  cada celula vira uma esfera de densidade, e o perfil cumulo
  empilha as esferas. O ajuste e so realizacao de ruido e escala:
  peso do Worley cai para 0,38 no perfil plano, 0,28 no Cb e 0,22
  no cumulo, coordenadas anisotropicas esticam na horizontal e
  achatam na vertical, o fBm ganha deformacao de dominio de 2
  oitavas, a borda ganha erosao fina de 2 oitavas proporcional a
  (1-n) e a media e o contraste sao recalibrados para a cobertura
  C da tabela continuar valendo. Tabela dos generos, perfil, limiar
  1-C, sigma, fase, iluminacao e integracao continuam os calculos
  dos especialistas, sem mudanca. Variantes medidas em amostra
  512x256 semente 7: A, peso baixo sem recalibracao, afinou o
  cumulus ate quase sumir. B, recalibracao unica, fechou Cb e
  stratocumulus. C, recalibracao por perfil, foi a escolhida pela
  amostra olhada e pela metrica simples de borda suave contra
  nucleo duro na metade do ceu do panorama, que caiu de 11,31 para
  8,94 no cumulus e de 11,37 para 8,30 no cumulonimbus, com nucleo
  mais presente. A metrica e fraca, mistura ceu claro do horizonte
  com borda de nuvem, entao ela apoia e nao decide. Comparacao
  visual em `amostras/comparacao-algodao.png`. Limite: stratocumulus
  continua camada quase uniforme, como antes, e o topo do panorama
  estica a nuvem do zenite pela projecao equiretangular.
- Sem espalhamento multiplo da atmosfera, so o simples com sombra da
  Terra e ozonio. Na nuvem, as tres ordens da formula de luz.

## Agua

Soma de 20 ondas direcionais com vetores de onda inteiros no dominio
de 64 m por 64 m, logo tileavel, profundidade de 20 m. Dominio,
profundidade, espectro e amplitudes sao escolha artistica. A fisica e
a relacao entre numero de onda, frequencia e fase:

```
omega^2 = g k tanh(k h)
g = 9,80665 m/s^2, valor convencional exato
eta(x,t) = soma A_i sen(k_i . x - omega_i t + fase_i)
gradiente analitico termo a termo
```

Limites conferidos: raso `c = sqrt(g h)`, fundo `c = sqrt(g/k)`.

Reflexao: Fresnel de Schlick com `n = 1,333` para agua a 20 C e
589 nm, `F0 = ((n-1)/(n+1))^2 = 0,020373`. Especular GGX com
rugosidade 0,12, escolha artistica. Reflexo do ceu precomputado uma
vez por geracao no zenite, aproximacao declarada. Espuma e detalhe
capilar fBm sao artisticos.

## Iluminacao e energia

BRDF difusa de Lambert `f = albedo / pi`. A integral no hemisferio
com peso cosseno e exatamente o albedo, portanto menor ou igual a 1
para albedo valido. A validacao integra numericamente e confere.
Ambiente hemisferico e fator de exposicao sao artisticos e estao
declarados no codigo. Normal do campo procedural vem do gradiente
analitico com escala de relevo artistica. Normal dos campos do Enki
vem de diferenca central na grade em m/m, mesmo metodo do
`World::grad` do Enki, porque ali o dado e grade e nao funcao.

## Tipo e campos do Enki

Contrato lido em `Enki-Open-WorldGenerator`, `src/terrain/mod.rs`,
struct `World`: grade `n` por `n`, `world` e `sea` em metros,
`height` em metros, `river`, `temp` e `humid` em 0..1, sem o campo `water`, que e gabarito de teste fora da Ishtar,
`mask` 1 dentro e 0 fora, indice `j*n+i`, celula `world/(n-1)`.
`gerar_campos` no Rust e `ishtar_gerar_campos` na C ABI recebem os
cinco campos `f32` e a mascara emprestados, sem copiar o `World`, e
geram tipo ou tipo iluminado no Fortran. Limiares de bioma e cores
sao escolha artistica declarada, para ajustar contra o `biomes.rs`
da Haruna. Nenhuma API do Enki foi inventada: a integracao e passar
os vetores que o `World` ja tem.

## Paralelo e compressao

OpenMP por linhas com `schedule(static)`, pixel independente, mesmo
resultado com 1 e 4 threads conferido byte a byte nas amostras nesta
maquina. A VM de medicao tem cota de CPU compartilhada, entao o ganho
paralelo medido aqui e ruidoso e nao e promessa para o servidor.

Compressao sem perda: filtro Sub ou Up por linha e LZ77 guloso com
janela de 65535. Pacote comprimido usa o byte reservado igual a 1 e
hash do payload original. Numeros no README.

## Raios solares, sombra e fluxo, equacoes do especialista

Equacoes trazidas por Mateus em 2026-12-28 de especialista anonimo,
engenheiro investigador, credito generico sem identificacao. Ele
declarou que nao sabe o que a Haruna exigiria, que as escolhas sao
as que ele faria e que vale confirmar com ela nivel de precisao e
o que sera avaliado. Pergunta aberta registrada, implementacao nao
travada por isso. Ele tambem declarou que nao rodou os testes de
criterio que passou: criterios dele, execucao nossa, numeros
medidos um a um na validacao, sem arredondar reprovacao.

Sol: latitude e dia do ano como parametros declarados do mundo,
declinacao -23,44 cos(360 (N+10)/365) graus, angulo horario de
15 graus por hora solar, equacao do tempo opcional so para hora de
relogio com longitude e fuso declarados. EET usa latitude -20 e
dia 80, escolha declarada, nao lugar real.

Sombra de montanha: varredura do relevo em linhas na direcao do
sol, custo proporcional ao numero de celulas,
Hs(i) = max(z(i), Hs(i-1) - ds tan(theta_s)), sombra se
Hs(i-1) - ds tan(theta_s) maior que z(i), com curvatura da Terra
subtraindo o incremento de d^2/(2R) por passo e penumbra suave
logistica declarada. Borda medida na crista reta dentro de poucas
celulas. Mapa de horizonte com 32 a 64 azimutes fica como opcao
declarada para muitos horarios; hoje o cache e por hora e lado.
Copas de arvore sao esferas com transmitancia de folhagem
exp(-0,5 DAF caminho), DAF declarado de 1,2 por metro, buckets de
chunk de 64 m e amostra deterministica de no maximo cerca de
12 mil copas por chamada no EET, adaptacao de desempenho declarada
para nao regredir o voo que a Haruna arrumou.

Primitivas de raio validadas contra casos analiticos: plano,
caixa, cilindro, esfera com caminho interno, triangulo de
Moller-Trumbore e marcha sobre o relevo com bisseccao. No EET so
terreno e copas entram na sombra da regiao visivel; caixa,
cilindro e triangulo ficam prontos para casas, postes e malhas.

Fluxo: aguas rasas bem balanceadas, estado (h, hu, hw), fundo
b = height, eta = h + b, reconstrucao hidrostatica com
b* = max(bL, bR), fluxo de Rusanov com correcao de pressao,
CFL 0,4, atrito de Manning com mapa n(x,z) derivado dos campos,
vegetacao umida 0,070, pedra em encosta 0,040, cascalho de rio
0,030, terra 0,025, concreto 0,013 reservado para construcao.
Sem fonte de entrada o rio drena no tempo simulado; passos pelo
orcamento de cerca de 3 milhoes de celula-passo por chamada e
teto de seguranca declarado de 6 m/s. Lago para iluminacao usa
onda de vento na normal, circulacao lenta nao aparece sem
transporte, como o especialista observou.

Criterios medidos na validacao: lago parado com ilha emersa apos
10^4 passos, v_max 4,17e-15 m/s e erro de eta zero em f32, massa
relativa zero, CFL maximo 0,8, h_min zero, caustica plana C menos
1 igual a zero, bloqueio opaco com Vobj zero dando Esol zero
exato, nuvem placa tau 50 com T 1,93e-22 e tau 0,3 com T 0,7408.
Canal reto Manning V 1,673 m/s e Q 33,465 m3/s, com parede
Q 26,759 m3/s. Crista de 500 m com sol a 3 graus, sombra
analitica de 9540 m, visibilidade zero a 5,9 km e 1 a 14,9 km na
grade de teste. Ritter: tempo 2,856 s, velocidade na barragem
3,888 m/s contra 4,18 analitico, frente seca intacta.

Otica da agua: Fresnel de Schlick F0 0,02, Snell n 1,333,
Beer-Lambert kappa (0,35, 0,06, 0,01) por metro, brilho Blinn
m 200, caustica de referencia C = A_plana/A_ondulada com o raio
refratado intersectando o fundo e energia N.s/N.y, correcao do
especialista. No shader do EET a caustica e aproximacao declarada
por divergencia da normal. Feixe bloqueado com o mesmo termo em
todo lugar, Tfeixe = V Vobj Tnuvem, e ambiente de ceu diferente
de zero na sombra. Raio crepuscular e perspectiva aerea ficam na
integracao de ceu existente, que ja soma espalhamento com
transmitancia de atmosfera e nuvem; V do terreno no ceu e
adaptacao declarada pendente.

Queda dagua: borda onde o nivel da Ishtar cai mais que
max(2 m, 0,25 celula) para vizinho molhado mais baixo, com fluxo
nao contrario a direcao da queda e montante ate 12 m de
profundidade. Vazao aproximada da celula
Q = max(u.d, 0,15) min(h, 3) celula, piso de velocidade e teto de
profundidade efetiva declarados para lago profundo nao virar
vazao absurda. Goticula: p = p0 + v0 t - (g/2) t^2 na vertical,
g 9,81, impacto na raiz positiva de y0 + vy t - g t^2/2 = y_chao,
morte no impacto. Nascimento proporcional a vazao, respingo no pe
e LOD sao apresentacao do EET, com teto de instancias declarado.
Validacao com degrau de 10 m: 32 bordas, t de impacto 1,428 s.

Hibrido do grupo de especialistas: rio na grade de aguas rasas,
lago com Gerstner Hs = 0,0016 U sqrt(F/g) e
Tp = 0,286 (U/g) (g F/U^2)^(1/3), dispersao omega^2 = g k tanh(k h)
e soma de Qi Ai Di cos(theta_i) com soma Qi ki Ai menor ou igual a
1; normais do rio em duas fases; queda fora da grade, vazao que
sai vira particula Np = rho q dz dt / mp, arrasto
dv/dt = g - (v - v_ar)/tau, impacto devolvendo
h_poco += mp/(rho dx dz); espuma e nevoa com decaimento
exp(-t/tau_f) e fase Henyey-Greenstein na nevoa. Validado: Hs de
0,0343 m e Tp de 0,7146 s para U 3 m/s e F 500 m, massa grade mais
particulas mais saidas com erro zero no caso de referencia.
Simplificacao declarada: Gerstner e normais so desenho, nao
empurram a agua; Boussinesq seria o passo para interacao.

Perguntas para o auditor especialista e para a Haruna: nivel de
precisao exigido e o que sera avaliado, DAF e raio de copa por
especie, mapa de Manning por leito real, fonte de entrada do rio
para nao drenar, penumbra do disco solar com M amostras e mapa
de horizonte para muitos horarios.

## Tempo atmosferico e nuvens candidatas

Decisao de Mateus com amigos especialistas em 2026-12-29, credito
generico sem identificacao. Cada modelo vira candidato: o tempo
decide quanto aparece, o vento para onde vai.

```
gama = ln(UR) + 17,62 T/(243,12+T)
Td = 243,12 gama/(17,62-gama)
zLCL = 125 (T-Td) m
Gamma = -dT/dz K/km
Cbase = 1 - sqrt((1-UR)/(1-URc)) se UR > URc, senao 0
URc = 0,8 baixo, 0,7 medio e alto
C = C + (Calvo-C)(1-exp(-dt/tau))
off = off + V(z) dt, p = x-off
q = (p.x/Lx, h/Ly + t/(4 tau), p.z/Lz)
cirrus: p = x-off + (V(zt)-Vmed)(zt-h)/vq, vq = 0,5 m/s
```

Limiares iniciais para calibrar: Cu com sol aquecendo, Gamma
baixo maior que 7 e zLCL menor que 3 km, alvo 0,35 menor no ar
seco; Cb com CAPE maior que 1000 e UR media maior que 0,5, alvo
0,3; St com UR baixa maior que 0,95, estavel e vento menor que
5 m/s; Sc com UR baixa maior que 0,8 e inversao, alvo limitado a
0,7; Ns com baixa e media umidas e ar subindo; As e Cs estaveis
subindo; Ac e Cc com Gamma da camada maior que 6; Ci com UR alta
maior que 0,7 sem subida forte. Estratos usam Cbase. Tau: Cu
600 s, Cb 1800 s, Ci 3600 s, demais 7200 s.

Adaptacoes declaradas: estavel e Gamma menor ou igual a 6 na
camada, 5 embaixo para stratus; umido do Ns e UR maior que 0,85
nas duas camadas; topo do Cu e do Cb pelo perfil simples da parcela
da secao de granulacao e topo convectivo, sem sondagem completa; integracao de cima para baixo com passos por genero de
8 a 24 no modo tempo; tau_s do Sol so do proprio genero. Jitter
do raio, oitava menor que o pixel fora, peso do Worley caindo com
a pegada e stratocumulus com mais 1-Worley sao realizacao de
ruido e integracao, nao formula nova.

Numeros medidos na validacao e no smoke estao no README, secao
0.8.0. Perguntas para os amigos e para a Haruna: calibracao dos
limiares, topo convectivo por parcela, sombra entre generos e
nivel de precisao exigido.

## Granulacao perto do Sol, topo convectivo e METAR

Correcoes dos amigos especialistas trazidas por Mateus em
2026-12-29, credito generico sem identificacao.

```
jitter = frac(azul(pixel) + 0,618034 quadro)
L = L_ant + (L_novo - L_ant)/N
g_n = 0,8 * 0,5^n
Pn_n = 0,7 HG(g_n) + 0,3 HG(-0,3 * 0,5^n)
Tamb(z) = Ts - Gamma z
Tp(z) = Ts - 9,8 z ate zLCL, Tp(zLCL) - 6 (z - zLCL) acima
z_topo = zLCL + (9,8 - Gamma) zLCL / (6 - Gamma), Gamma < 6
```

Adaptacoes declaradas: `azul(pixel)` e o gradiente
entrelacado de Jimenez, espectro azul aproximado
deterministico sem tabela. Panorama estatico em cache nao
tem quadro seguinte nem reprojecao viavel, entao a
acumulacao e o equivalente deterministico por multiplas
amostras com a mesma sequencia de jitter e a mesma media
corrida, N igual a 8 com mu maior ou igual a 0,90 e 12 com
mu maior ou igual a 0,97, teto declarado dentro de 8 a 16.
Amplitude do jitter em rampa de 0,15 do passo longe do Sol
a passo inteiro dentro da regiao acumulada, porque amostra
unica azul ditheriza em xadrez, medido. Passos de vista um
quarto a mais entre mu 0,8 e 0,9 e tres quartos por amostra
dentro da acumulacao. Tau ate o Sol com dois subsegmentos
de Simpson em todo o ceu, tres com mu maior ou igual a
0,97, e um so quando sigma do ponto vezes extensao do
segmento fica abaixo de 0,3. Subdivisao so perto do Sol
desenhava circulo de fronteira, porque um Simpson so
superestima o tau e escurece: a correcao vale no ceu
inteiro. Pesos 0,7 e 0,3 da fase ficam e o lobulo traseiro
isotropiza na mesma razao do dianteiro, integral 1 por
ordem conferida na validacao.

Topo convectivo: Gamma da camada media, Cu limitado a
2,5 km da tabela do genero, Cb ate a tropopausa de cerca
de 15 km quando Gamma maior ou igual a 6. Inversao com
altura limita na funcao `topo_convectivo_km`, mas a entrada
do tempo ainda traz inversao sim ou nao sem altura, entao
esse limite nao entra no preset ainda. Excesso da parcela
no zLCL de (9,8 - Gamma) zLCL e hipotese do perfil simples
como passado, declarada para auditoria dos especialistas:
sem excesso, com o mesmo Ts dos dois lados, a parcela
chegaria fria ao zLCL e o cruzamento pedido nao existiria.
6 K/km umido e media aproximada, nao sondagem completa.

Granulacao medida no README, secao 0.9.0, com metodo,
cenario, regiao e numeros antes e depois. Tempos por
preset antes e depois na mesma secao.

Calibracao METAR em `ferramentas/calibracao_metar.py` com
dados reais do Iowa Environmental Mesonet, SBKP Viracopos
Campinas SP, 2026-12-18 a 2026-12-28 UTC, ajuste de
2026-12-18 a 2026-12-23 com 153 observacoes e conferencia
de 2026-12-24 a 2026-12-28 com 128, sem vazamento.
Cobertura alvo por pontos medios em oitavos, FEW 1,5/8,
SCT 3,5/8, BKN 6/8 e OVC 1, CAVOK e NSC como cobertura
significativa zero declarada. UR derivada por Magnus,
zLCL igual a 125 (T - Td). Numeros e candidatos nao
promovidos no README, secao 0.9.0. Limite de um aeroporto
em 11 dias de verao convectivo e de METAR de superficie
sem perfil vertical: URc medio e alto, Gamma, CAPE, subida
e inversao nao sao identificaveis nessa fonte.

## Astronomia, orbitas e astros atras do ceu

Receita trazida por Mateus em 2026-12-29 de amigos especialistas,
credito generico sem identificar ninguem. Exagero artistico
declarado sobre a fisica, no mesmo espirito do preset de ceu
colorido existente, que continua valendo por cima. Sem
astronomia definida no pedido, o ceu e o de antes, um sol so
pela elevacao e azimute, sem custo novo medido no caminho.

Orbitas de Kepler do planeta e dos sois em torno do baricentro
e das luas em torno do planeta, configuraveis ate 4 sois e 4
luas:

```
M = 2 pi (t - t0)/P
E - e sen E = M, Newton a partir de M + e sen M
r = a (1 - e cos E)
nu = 2 atan(sqrt((1+e)/(1-e)) tan(E/2)), forma estavel em atan2
rotacao do planeta theta = 2 pi t/Tdia + fase
```

Referencial inercial equatorial com y no polo do planeta.
Inclinacao do eixo entra na inclinacao da orbita do planeta ao
plano equatorial, latitude e rotacao dao a base local leste,
cima e sul do panorama. Direcao, distancia, intensidade, cor,
raio angular, fase e eclipse de cada corpo saem em
`definir_astronomia` no Rust para o EET iluminar e sombrear com
a mesma efemeride que desenha o ceu.

Varios sois somam na atmosfera e na nuvem, cada um com direcao,
cor de Planck e intensidade E proporcional a L/r^2 normalizada
para E igual a 20 com L igual a 1 a 1 UA, a escala do ceu
existente. Par apertado e segundo sol distante sao so
parametros de orbita e luminosidade. O preset `dois-sois` usa
par apertado com a igual a 0,18 UA para cada sol, periodo de
56 dias, fases opostas e planeta a 1,35 UA.

Luas sao esferas iluminadas por todos os sois,
L = albedo/pi soma E max(0, N.s), raio angular asin(R/distancia),
fase pela geometria sol, planeta e lua e eclipse pela area de
sobreposicao dos discos, que desconta a intensidade do sol
eclipsado. Sombra do planeta na lua pela separacao ao ponto
antissolar contra o raio angular do planeta visto da lua, com
penumbra suave. Detalhe de superficie da lua por fBm e escala
dos discos de sol e lua no panorama sao exagero artistico
declarado: disco real some num panorama de ceu inteiro.

Estrelas: 9000 uniformes na esfera por hash deterministico da
semente, magnitude m = 6,5 + 2 log10(rand) com piso declarado
em menos 1,5, fluxo proporcional a 10^(-0,4 m), temperatura de
3000 a 30000 K com maioria fria por T = 3000 + 27000 u^3 e cor
de Planck em 610, 550 e 465 nm,
B proporcional a lambda^-5/(exp(hc/(lambda k T)) - 1),
dessaturada por mistura com branco declarada para estrela fraca
nao virar pontilhado laranja.

Galaxia integrada ao longo do raio a partir de observador a
8 kpc do centro, declarado:

```
rho = exp(-r/2,6) exp(-|z|/0,3)
      (1 + 0,8 cos(2 (theta - ln r/tan 13 graus))), r e z em kpc
poeira com transmitancia exp(-tau), tau acumulado de disco fino
modulado por ruido
```

Halo difuso somado a densidade e exagero artistico declarado,
sem ele a faixa sai fina demais no panorama, medido na amostra.
A densidade da receita continua em `galaxia_densidade`,
validada como passada. Nebulosas sao tres esferas integradas
frente a tras,
rho = max(0, fbm3(p + fbm3(p)) - 0,5) exp(-|p|^2/R^2) com a
escala do envelope declarada no codigo, L += T cor rho ds e
T *= exp(-kappa rho ds), cores de hidrogenio vermelho, oxigenio
verde azulado e reflexao azul.

Galaxia, nebulosa e estrelas moram em panorama equiretangular
inercial em cache de quatro entradas com despejo do menos
usado, chave completa de semente, tamanho, ganhos e numero de
estrelas, teto de 1024 de largura declarado. Rotacao, latitude
e tempo nao entram na chave: o fundo e inercial e quem gira e a
amostragem. Composicao atras da atmosfera e da nuvem existentes:

```
L = Lceu + Tatm Tnuvem Lastros
```

com Tatm da integral da atmosfera na direcao e Tnuvem da marcha
da nuvem, produto entre generos no modo tempo. Nuvem opaca
zera os astros. De dia o fundo de estrelas, galaxia e nebulosa
some por exposicao, fator 0,004/(0,004 + luminancia do zenite),
sem apagar disco de sol nem lua. Morro do horizonte continua
ocluindo tudo atras dele.

Presets: `noite-limpa`, `dois-sois`, `lua-cheia`, `galaxia` e
`por-do-sol-lua`, cada um com tempo e fase de rotacao escolhidos
para a cena declarada no nome. Amostras em
`amostras/astronomia/`, olhadas uma a uma. Cores fortes, claras
e chamativas a pedido de Mateus em 2026-12-29 para a Haruna:
saturacao e contraste altos na apresentacao do ceu todo, azul
vivo, sol amarelo e vermelho fortes, galaxia e nebulosa
coloridas e lua clara, apresentacao declarada depois da
radiancia validada. ISHTAR_CEU_FISICO=1 desliga o exagero
inteiro, com disco no raio real, cor de Planck pura no disco e
fundo atenuado.

Validacao: Kepler circular e excentrico com e igual a 0,5 e
0,9 contra E conhecido, residuo abaixo de 1e-12, periastro e
afastro, rotacao e base local, fase de lua cheia, nova e quarto
exatas nas geometrias, eclipse total, nenhum, anular e parcial
contra area conhecida, magnitude com razao 100 em 5 magnitudes,
Planck a 3000, 5778 e 30000 K contra os valores da formula,
irradiancia L/r^2, densidade da galaxia no braco, dia
escondendo estrela por exposicao com incremento abaixo de 0,03
contra 1 a noite, composicao com nuvem opaca zerando os astros
exatamente e efemeride integrada com lua nova eclipsando 94,3
por cento do disco e intensidade caindo na mesma fracao.

Limites: orbitas de dois corpos sem perturbacao mutua, sois e
planeta em torno do baricentro sem resolver massa de verdade,
lua ilumina atmosfera e nuvem pelo luar declarado, sem sombra propria, estrela nao e atenuada pela
poeira da galaxia, nebulosa em esfera declarada e nao campo
livre, e a apresentacao artistica do ceu satura o fundo como
satura o resto. Perguntas para os amigos e para a Haruna:
escala dos discos e ganhos do fundo no nivel dela, lua
iluminando a nuvem e o terreno, e se a efemeride vira relogio
do mundo no Temenanki ou continua parametro do pedido.

## O que a Haruna provavelmente vai querer mudar

- Limiares e cores de bioma contra o `biomes.rs` dela.
- Espalhamento multiplo da atmosfera e refinamento da tabela de transmitancia.
- Espectro de ondas da agua, talvez Phillips ou JONSWAP com vento.
- Exposicao, gama e ganhos de canal.
- Backend GPU atras da C ABI, com a validacao como contrato.
- Formato final do pacote e tipo de mensagem no Temenanki-Server.

## Composicao, sombra por sol, editor e relogio, 2026-12-29

Correcao dos amigos trazida por Mateus, credito generico.
Composicao do fundo para a frente, mapeamento de cor uma
unica vez no final. Espaco fora da atmosfera: estrelas,
galaxia e nebulosas em panorama inercial, lua escondendo
atras, sol por cima, dois astros sobrepostos vale o mais
proximo. Ar e nuvem compoem com transmitancias na mesma
ordem da marcha unica dos amigos, passos curtos dentro das
camadas de nuvem e longos fora; declarado: as marchas de
atmosfera e nuvem continuam separadas e compostas por
transmitancia, nao fundidas literalmente em uma marcha so.
Fundo da marcha e superficie ou fundo de astros. Exposicao
automatica pela media logaritmica da luminancia,
k preso entre 0,20 e 3,0 vezes a exposicao manual do
editor, suavizado entre geracoes para nao piscar, kmax
impedindo noite clara como dia. Pixel final
255 (1 - exp(-k L))^(1/2,2), cores fortes claras e
chamativas como apresentacao declarada depois da fisica,
misturadas pelo controle de cor forte do editor, 0 so
fisica mapeada e 1 apresentacao cheia. ISHTAR_EXPOSICAO_FIXA=1
fixa k em 1 para teste de equivalencia.

Sombra por sol removendo o limite declarado anterior: para
cada sol k acima de -0,27 grau, varredura de horizonte no
azimute dele, Hs,k(i) = max(z(i), Hs,k(i-1) - ds tan
theta_k), Vk fracao do disco visivel com rampa suave de
-0,27 a +0,27 grau. Luz direta somada
Ld = rho/pi soma_k Ek Tatm,k Tnuvem,k Vk max(0, N.sk).
Mesmo Vk entra na agua, em Esol e no brilho, e nos raios
crepusculares da atmosfera e da nuvem, para segundo sol
atras de morro nao iluminar atraves dele. Custo linear com
o numero de sois. Cache de sombra do EET recalcula so
quando o sol move mais de 0,25 grau. Luar entra na soma de
fontes da atmosfera e da nuvem com irradiancia artistica
declarada, 0,015 do sol vezes ganho, fase e albedo, cor
azulada forte, sem sombra propria da lua.

Editor de ceu completo nas interfaces da Ishtar e do EET,
persistido, com CLI equivalente e chave de cache incluindo
tudo: quantidade de sois de 1 a 4, luas de 0 a 4,
intensidade de galaxia, nebulosa, estrelas e luar,
exposicao, cor forte artistica, clima e tempo acelerado.
Valores padrao vem dos presets. Limites validados no Rust
antes do Fortran.

Validacao nova: fracao do disco nos limites, luz direta
somada por sol com Vk contra a formula, vale entre dois
morros com sois em azimutes opostos sombreado dos dois no
fundo e iluminado por um na encosta, segundo sol atras de
morro sem feixe, polo do panorama sem leque ao olhar para
cima, exposicao alvo presa, segundo sol com luminosidade
zero devolvendo o ceu anterior exato com exposicao fixa e
mesma semente, luar no zenite acima de zero contra zero
sem lua. Custo de sombra medido no EET crescendo com o
numero de sois, linear na faixa medida.

## Material procedural

Campo de material periodico no tile unitario: fbm com
gradiente analitico em tres escalas, deformacao de dominio
periodica, voronoi periodico com centro sorteado por hash
para placas, torroes e aglomerados, e padrao senoidal com
coeficiente inteiro para fios, ondulacao, estratos e casca,
tudo fechando nas bordas por construcao. Cor forte e escolha
artistica declarada, altura relativa em faixa e normal
derivada do gradiente do campo convertido pela escala fisica
do tile, normalizada. No terreno, pesos suaves por altitude,
inclinacao, temperatura e umidade, dois materiais dominantes
amostrados em coordenadas do mundo, LOD por tamanho de celula
misturando para a cor media e gradiente do detalhe somado a
normal da iluminacao. Limite de nucleos aplica
`omp_set_num_threads` a todos os lacos paralelos do nucleo.
Validado: tile exato, faixa, normal unitaria e nucleos.
