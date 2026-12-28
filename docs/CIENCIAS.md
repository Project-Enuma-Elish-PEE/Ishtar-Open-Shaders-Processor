# Ishtar, notas de ciencia da iteracao 2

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
sol por compatibilidade e converte na entrada. Hash de ruido usa 53
bits, exatos em `real64`.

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

## Ceu

Espalhamento simples Rayleigh mais Mie, forma fechada com massa de ar:

```
P_R(mu) = 3/(16 pi) (1 + mu^2)
P_M(mu) = 3/(8 pi) (1-g^2)/(2+g^2) (1+mu^2)/(1+g^2-2g mu)^(3/2)
AM(z) = 1 / (cos z + 0,50572 (96,07995 - z_graus)^(-1,6364))
tau = (beta_R H_R + beta_M_ext H_M) AM
L = fonte (1 - exp(-(tau_vista + tau_sol))) exp(-tau_sol/2)
fonte = (beta_R H_R P_R + beta_M_esp H_M P_M) / (beta_R H_R + beta_M_ext H_M)
```

Constantes e fontes:

- `beta_R = (5,802; 13,558; 33,100) x 10^-6 1/m` em 680, 550 e
  440 nm, `H_R = 8000 m`, `H_M = 1200 m`: Bruneton e Neyret 2008,
  Precomputed Atmospheric Scattering, e Hillaire 2020.
- `beta_M_esp = 3,996 x 10^-6 1/m`, `beta_M_ext = 4,440 x 10^-6 1/m`,
  `g = 0,8` Cornette e Shanks: Hillaire 2020.
- Massa de ar: Kasten e Young 1989, Revised optical air mass tables
  and approximation formula, Applied Optics 28, 4735 a 4738.
- Raio angular medio do Sol 0,00465 rad para o disco.

Aproximacoes declaradas: atmosfera plano-paralela com densidade
exponencial integrada pela massa de ar, atenuacao do sol no ponto
medio, sem espalhamento multiplo, sem ozonio, irradiancia solar no
topo normalizada em 1 por canal. Exposicao, gama 2,2 e ganhos de
canal 1,35, 1,0 e 0,85 sao escolha artistica. Nuvem fBm e artistica.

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
`height` e `water` em metros, `river`, `temp` e `humid` em 0..1,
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

## O que a Haruna provavelmente vai querer mudar

- Limiares e cores de bioma contra o `biomes.rs` dela.
- Espalhamento multiplo e ozonio no ceu, ou LUT estilo Bruneton.
- Espectro de ondas da agua, talvez Phillips ou JONSWAP com vento.
- Exposicao, gama e ganhos de canal.
- Backend GPU atras da C ABI, com a validacao como contrato.
- Formato final do pacote e tipo de mensagem no Temenanki-Server.
