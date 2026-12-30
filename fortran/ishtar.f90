! Ishtar Open Shaders-Processor, iteracao 3 cientifica.
! Nucleo Fortran em precisao dupla (real64): processamento de tipo, ceu,
! iluminacao e agua. Biblioteca chamavel via C ABI (bind(C)).
! Saida RGBA8, linha a linha, origem no canto superior esquerdo.
!
! Politica de entropia (correcao da Haruna via Mateus, 2026-12-28):
! o shader roda so no servidor e pode ser entropico, nao precisa ser
! bit a bit preciso como o gerador de mundo Enki. Aqui a semente da
! reprodutibilidade pratica na mesma maquina e no mesmo build, util
! para cache e teste. Nao ha promessa de bits identicos entre CPU, GPU,
! compiladores ou arquiteturas. Cache, pacote e hash continuam exatos
! sobre os bytes produzidos.
!
! Fisica e fontes, detalhe no README:
! - Ceu: atmosfera esferica com espalhamento simples Rayleigh e Mie,
!   absorcao por ozonio, sombra da Terra e nuvens volumetricas dos
!   10 generos. Calculos trazidos por Mateus de especialistas
!   consultados por ele, sem identificacao, em 2026-12-28. Coeficientes
!   conferem com Bruneton e Neyret 2008 e Hillaire 2020.
! - Agua: soma de ondas de gravidade com relacao de dispersao
!   omega^2 = g k tanh(k h), gradiente analitico, Fresnel de Schlick
!   com indice de refracao da agua e especular GGX normalizado.
! - Iluminacao: BRDF difusa de Lambert albedo/pi, cuja integral no
!   hemisferio e o albedo, menor ou igual a 1. Energia conferida na
!   suite de validacao.
! - Tipo: classificacao por altura, umidade, temperatura e inclinacao
!   com gradiente analitico do campo. Limiares e cores sao escolha
!   artistica declarada, nao constante fisica.
module ishtar_nucleo
  use, intrinsic :: iso_c_binding, only: c_int, c_int64_t, c_float, c_double, &
       c_ptr, c_f_pointer, c_loc
  use, intrinsic :: iso_fortran_env, only: real64, real32
  implicit none
  private
  public :: gerar, gerar_campos, gerar_campos_sois, superficie_agua
  public :: gerar_normal_agua, definir_visibilidade_sois
  public :: luz_direta_sois, fracao_disco_sol
  public :: sol_posicao, sol_posicao_dia, velocidade_manning
  public :: sombra_solar, fluxo_agua
  public :: detectar_quedas, goticula_posicao, goticula_impacto
  public :: fresnel_agua, refracao_snell, beer_lambert
  public :: passo_raio_crepuscular
  public :: raio_plano, raio_caixa, raio_cilindro, raio_esfera
  public :: raio_triangulo, raio_terreno, transmitancia_folha
  public :: sombra_copas
  public :: transmitancia_feixe, esol_direto
  public :: transmitancia_nuvem_placa, caustica_fator
  public :: apresentacao_ceu
  public :: fase_rayleigh, fase_mie, massa_de_ar, dispersao_omega
  public :: fresnel_schlick, f0_agua, ruido_grad, fbm_grad, altura_grad
  public :: agua_campo, ceu_radiancia, brdf_lambert
  public :: onda_vento_hs, onda_vento_tp, particulas_da_vazao
  public :: densidades_atm, fase_hg, fase_nuvem, sombra_terra
  public :: profundidade_optica, transmitancia_lut, preparar_transmitancia
  public :: perfil_nuvem, densidade_nuvem, genero_info, radiancia_ceu
  public :: ponto_orvalho, base_convectiva_m, cobertura_base
  public :: transicao_cobertura, tau_genero, definir_tempo_atm
  public :: cobertura_estado, deslocamento_estado
  public :: ruido_azul_pixel, jitter_quadro, acumular_temporal
  public :: fase_nuvem_ordem, topo_convectivo_km, amostras_acumulacao
  public :: kepler_e, orbita_posicao, rotacao_planeta, base_local
  public :: fase_lua_fracao, eclipse_disco, fluxo_magnitude
  public :: magnitude_amostra, cor_planck, irradiancia_sol
  public :: exposicao_fundo, compor_astros, galaxia_densidade
  public :: exposicao_alvo, tom_exposicao, k_exposicao_atual
  public :: definir_astronomia, limpar_astronomia, astronomia_ativa
  public :: estado_astronomia, cache_panorama_astros
  public :: material_campo, gerar_material
  public :: definir_nucleos, nucleos_atual, definir_limites
  public :: N_GENEROS
  public :: dp

  integer, parameter :: dp = real64
  integer(c_int), parameter, public :: TIPO_CEU = 1_c_int
  integer(c_int), parameter, public :: TIPO_AGUA = 2_c_int
  integer(c_int), parameter, public :: TIPO_ILUMINACAO = 3_c_int
  integer(c_int), parameter, public :: TIPO_CLASSIFICACAO = 4_c_int

  real(dp), parameter :: PI = 3.14159265358979323846_dp
  ! Gravidade padrao, valor convencional exato definido em 1901.
  real(dp), parameter :: GRAVIDADE = 9.80665_dp
  ! Indice de refracao da agua a 20 C e 589 nm, valor tabelado usual.
  real(dp), parameter :: N_AGUA = 1.333_dp
  ! Atmosfera em km, calculos dos especialistas consultados por Mateus.
  real(dp), parameter :: R_TERRA = 6360.0_dp
  real(dp), parameter :: R_ATM = 6420.0_dp
  real(dp), parameter :: OBS_ALT = 0.6_dp
  real(dp), parameter :: E_SOL = 20.0_dp
  ! Rayleigh, Mie e ozonio ao nivel do mar, 1/km, canais RGB.
  real(dp), parameter :: BETA_R(3) = [5.802e-3_dp, 13.558e-3_dp, 33.100e-3_dp]
  real(dp), parameter :: BETA_M_ESP = 3.996e-3_dp
  real(dp), parameter :: BETA_M_EXT = 8.396e-3_dp
  real(dp), parameter :: BETA_O(3) = [0.650e-3_dp, 1.881e-3_dp, 0.085e-3_dp]
  real(dp), parameter :: ALTURA_R = 8.0_dp     ! km, escala Rayleigh
  real(dp), parameter :: ALTURA_M = 1.2_dp     ! km, escala Mie
  real(dp), parameter :: G_MIE = 0.8_dp
  integer, parameter :: N_GENEROS = 10
  ! Tabela dos 10 generos: base e topo em km, extincao sigma em 1/km,
  ! cobertura C, escalas Lx Ly Lz em km, ruido 1=E 2=G 3=Fb e perfil
  ! 1=plano 2=cumulo 3=Cb. Ordem: cirrus, cirrocumulus, cirrostratus,
  ! altocumulus, altostratus, nimbostratus, stratocumulus, stratus,
  ! cumulus, cumulonimbus.
  real(dp), parameter :: GEN_ZB(N_GENEROS) = [8.0_dp, 7.0_dp, 7.0_dp, 4.0_dp, &
       3.0_dp, 1.0_dp, 1.0_dp, 0.3_dp, 1.0_dp, 1.0_dp]
  real(dp), parameter :: GEN_ZT(N_GENEROS) = [9.0_dp, 7.3_dp, 9.0_dp, 4.4_dp, &
       5.0_dp, 4.0_dp, 1.5_dp, 0.7_dp, 2.5_dp, 12.0_dp]
  real(dp), parameter :: GEN_SIGMA(N_GENEROS) = [0.3_dp, 1.0_dp, 0.2_dp, &
       10.0_dp, 5.0_dp, 30.0_dp, 25.0_dp, 20.0_dp, 40.0_dp, 60.0_dp]
  real(dp), parameter :: GEN_COB(N_GENEROS) = [0.4_dp, 0.5_dp, 0.9_dp, 0.5_dp, &
       0.95_dp, 1.0_dp, 0.7_dp, 1.0_dp, 0.35_dp, 0.3_dp]
  real(dp), parameter :: GEN_L(3, N_GENEROS) = reshape([ &
       12.0_dp, 0.5_dp, 1.5_dp,  0.4_dp, 0.3_dp, 0.4_dp, &
       20.0_dp, 1.0_dp, 20.0_dp, 1.0_dp, 0.4_dp, 1.0_dp, &
       15.0_dp, 1.0_dp, 15.0_dp, 10.0_dp, 1.5_dp, 10.0_dp, &
       2.0_dp, 0.5_dp, 2.0_dp,   6.0_dp, 0.4_dp, 6.0_dp, &
       1.2_dp, 1.0_dp, 1.2_dp,   6.0_dp, 4.0_dp, 6.0_dp], [3, N_GENEROS])
  integer, parameter :: GEN_RUIDO(N_GENEROS) = [3, 2, 1, 2, 1, 1, 2, 1, 2, 2]
  integer, parameter :: GEN_PERFIL(N_GENEROS) = [1, 1, 1, 1, 1, 1, 1, 1, 2, 3]
  ! Tempo atmosferico, decisao de Mateus com amigos especialistas
  ! em 2026-12-29, credito generico: cada genero vira candidato, o
  ! tempo decide quanto aparece e o vento para onde vai. Estado
  ! guardado no nucleo: cobertura atual e alvo por genero, base e
  ! topo ajustados de Cu e Cb, deslocamento acumulado por camada
  ! e tempo de forma. So vale no render de genero 11, o ceu pelo
  ! tempo; genero manual continua com a tabela dos especialistas.
  logical, save :: tempo_ativo = .false.
  logical, save :: tempo_render = .false.
  real(dp), save :: cob_estado(N_GENEROS) = GEN_COB
  real(dp), save :: cob_alvo(N_GENEROS) = GEN_COB
  real(dp), save :: zb_estado(N_GENEROS) = GEN_ZB
  real(dp), save :: zt_estado(N_GENEROS) = GEN_ZT
  real(dp), save :: off_estado(2, N_GENEROS) = 0.0_dp
  real(dp), save :: vento_camada(2, 3) = 0.0_dp
  real(dp), save :: tempo_forma = 0.0_dp
  real(dp), save :: pixel_rad = 0.012_dp
  ! Tabela de profundidade optica ate o topo da atmosfera por altitude
  ! e cosseno do zenite da direcao. Pre-calculo declarado: a integral
  ! direta continua em profundidade_optica e a validacao mede o erro
  ! da interpolacao contra ela.
  integer, parameter :: LUT_NH = 97
  integer, parameter :: LUT_NMU = 257
  real(dp), save :: lut_tau(3, LUT_NH, LUT_NMU)
  logical, save :: lut_pronta = .false.
  ! Astronomia, receita trazida por Mateus de amigos especialistas
  ! em 2026-12-29, credito generico sem identificacao. Orbitas de
  ! Kepler do planeta e dos sois em torno do baricentro, luas em
  ! torno do planeta, rotacao com inclinacao de eixo e latitude.
  ! Exagero artistico declarado sobre a fisica, como o preset de
  ! ceu colorido: discos de sol e lua ampliados por escala
  ! configuravel, fluxo de estrela e ganhos de galaxia e nebulosa
  ! em unidades da radiancia do ceu existente. Fundo de estrelas,
  ! galaxia e nebulosa mora em panorama equiretangular inercial
  ! em cache: rotacao do planeta so muda a amostragem, nao refaz
  ! a integracao. Sem astronomia definida, o ceu e o de antes,
  ! um sol so pela elevacao e azimute do pedido.
  integer, parameter :: ASTRO_MAX_SOIS = 4
  integer, parameter :: ASTRO_MAX_LUAS = 4
  real(dp), parameter :: UA_KM = 149597870.7_dp
  logical, save :: astro_ativo = .false.
  real(dp), save :: astro_t_dias = 0.0_dp
  real(dp), save :: astro_lat = 0.0_dp
  real(dp), save :: astro_incl_eixo = 0.409_dp
  real(dp), save :: astro_dia_horas = 24.0_dp
  real(dp), save :: astro_fase_rot = 0.0_dp
  real(dp), save :: astro_rotacao = 0.0_dp
  real(dp), save :: astro_planeta(7) = 0.0_dp
  integer, save :: astro_n_sois = 0
  integer, save :: astro_n_luas = 0
  integer, save :: astro_n_estrelas = 9000
  ! Sois: orbita a e P t0 incl nodo argp, luminosidade relativa,
  ! temperatura K e raio km. a em UA, P e t0 em dias.
  real(dp), save :: astro_sois(10, ASTRO_MAX_SOIS) = 0.0_dp
  ! Luas: orbita com a em km, raio km e albedo.
  real(dp), save :: astro_luas(9, ASTRO_MAX_LUAS) = 0.0_dp
  real(dp), save :: astro_ganho_estrelas = 1.0_dp
  real(dp), save :: astro_ganho_galaxia = 0.035_dp
  real(dp), save :: astro_ganho_nebulosa = 0.8_dp
  real(dp), save :: astro_escala_disco_sol = 4.0_dp
  real(dp), save :: astro_escala_disco_lua = 6.0_dp
  real(dp), save :: astro_exposicao = 1.0_dp
  ! Editor de ceu: ganho do luar na soma J, exposicao manual
  ! multiplicando o k automatico e forca da cor artistica.
  real(dp), save :: astro_ganho_luar = 1.0_dp
  real(dp), save :: exposicao_manual = 1.0_dp
  real(dp), save :: cor_forte = 1.0_dp
  ! Exposicao automatica da composicao dos amigos: k suavizado
  ! no tempo entre geracoes, 0 ainda nao calculado. Fixa com
  ! ISHTAR_EXPOSICAO_FIXA=1 da k igual a 1, para o teste de
  ! equivalencia desligando nuvem ou segundo sol.
  real(dp), save :: k_exposicao = 0.0_dp
  logical, save :: exposicao_fixa = .false.
  ! Modo fisico ISHTAR_CEU_FISICO=1 desliga o exagero tambem na
  ! astronomia: disco no raio real, cor de Planck pura e fundo
  ! atenuado. Lido uma vez por gerar, nao por pixel.
  logical, save :: astro_fisico = .false.
  integer(c_int64_t), save :: astro_semente = 7_c_int64_t
  ! Estado calculado em definir_astronomia, direcoes locais no
  ! panorama do ceu: x leste, y cima, z sul.
  real(dp), save :: sol_dir_local(3, ASTRO_MAX_SOIS) = 0.0_dp
  real(dp), save :: sol_dist_ua(ASTRO_MAX_SOIS) = 1.0_dp
  real(dp), save :: sol_irrad_bruta(ASTRO_MAX_SOIS) = 0.0_dp
  real(dp), save :: sol_irrad(ASTRO_MAX_SOIS) = 0.0_dp
  real(dp), save :: sol_cor(3, ASTRO_MAX_SOIS) = 1.0_dp
  real(dp), save :: sol_raio_ang(ASTRO_MAX_SOIS) = 0.0_dp
  real(dp), save :: sol_eclipse(ASTRO_MAX_SOIS) = 0.0_dp
  ! Visibilidade do disco de cada sol para o observador, Vk da
  ! receita dos amigos em 2026-12-29: sombra calculada por sol e
  ! contribuicoes somadas. Quem chama, o EET, mede Vk na celula da
  ! camera pela varredura de horizonte de cada sol e entrega aqui;
  ! o termo entra no raio crepuscular da atmosfera e da nuvem, para
  ! o segundo sol nao iluminar atraves do morro no feixe. Padrao 1,
  ! sem terreno entre observador e sol, caminho de antes.
  real(dp), save :: vis_feixe_sol(ASTRO_MAX_SOIS) = 1.0_dp
  real(dp), save :: lua_dir_local(3, ASTRO_MAX_LUAS) = 0.0_dp
  real(dp), save :: lua_dist_km(ASTRO_MAX_LUAS) = 1.0_dp
  real(dp), save :: lua_raio_ang(ASTRO_MAX_LUAS) = 0.0_dp
  real(dp), save :: lua_fase(ASTRO_MAX_LUAS) = 0.0_dp
  real(dp), save :: lua_sombra(ASTRO_MAX_LUAS) = 0.0_dp
  ! Panorama inercial do fundo, RGB em real32, cache de quatro
  ! entradas com despejo do menos usado: alternar preset de dia
  ! e de noite nao refaz a integracao a cada troca.
  type :: pano_slot
    real(real32), allocatable :: dados(:, :, :)
    integer :: w = 0
    integer :: h = 0
    integer(c_int64_t) :: semente = -1_c_int64_t
    real(dp) :: chave(4) = -1.0_dp
    integer :: uso = 0
  end type pano_slot
  type(pano_slot), save :: astro_panos(4)
  integer, save :: astro_pano_atual = 0
  integer, save :: astro_pano_relogio = 0
  integer, save :: astro_pano_acertos = 0
  integer, save :: astro_pano_faltas = 0
  ! Dominio fisico da textura de agua e profundidade, escolha artistica.
  real(dp), parameter :: AGUA_LADO_M = 64.0_dp
  real(dp), parameter :: AGUA_PROF_M = 20.0_dp
  integer, parameter, public :: N_ONDAS = 20
  ! Materiais procedurais, pedido de Mateus em 2026-12-29. A ordem
  ! e contrato com o Rust: grama, terra, areia, pedra, rocha, neve,
  ! tronco, copa e folha. Cor forte e escolha artistica declarada
  ! para a Haruna, sobre campo de altura e normal derivados.
  integer, parameter, public :: MAT_GRAMA = 1
  integer, parameter, public :: MAT_TERRA = 2
  integer, parameter, public :: MAT_AREIA = 3
  integer, parameter, public :: MAT_PEDRA = 4
  integer, parameter, public :: MAT_ROCHA = 5
  integer, parameter, public :: MAT_NEVE = 6
  integer, parameter, public :: MAT_TRONCO = 7
  integer, parameter, public :: MAT_COPA = 8
  integer, parameter, public :: MAT_FOLHA = 9
  integer, save :: nucleos_omp = 0
  ! Tetos do perfil de hardware, aplicados pelo Rust. Padrao e o
  ! comportamento historico: panorama 1024, quatro vagas, 9000
  ! estrelas. Perfil minimo baixa para 512, uma vaga e 2500.
  integer, save :: limite_pano_w = 1024
  integer, save :: limite_pano_vagas = 4
  integer, save :: limite_estrelas = 60000

contains

  ! Hash inteiro de (x, y, semente, canal) para [0,1) com 53 bits,
  ! exatos em real64.
  pure function hash2(x, y, semente, canal) result(v)
    integer(c_int64_t), intent(in) :: x, y, semente, canal
    real(dp) :: v
    integer(c_int64_t) :: h
    h = semente + canal * 2685821657736338717_c_int64_t
    h = ieor(h, x * 3202034522624059733_c_int64_t)
    h = ieor(h, y * 3935559000370003845_c_int64_t)
    h = ieor(h, ishft(h, -29))
    h = h * 2685821657736338717_c_int64_t
    h = ieor(h, ishft(h, -32))
    v = real(iand(h, 9007199254740991_c_int64_t), dp) / 9007199254740992.0_dp
  end function hash2

  ! Interpolacao quintica de Perlin, C2 nas bordas da celula.
  ! suave(t) = 6t^5 - 15t^4 + 10t^3, derivada 30t^2(t-1)^2.
  pure function suave(t) result(v)
    real(dp), intent(in) :: t
    real(dp) :: v
    v = t * t * t * (t * (t * 6.0_dp - 15.0_dp) + 10.0_dp)
  end function suave

  pure function suave_d(t) result(v)
    real(dp), intent(in) :: t
    real(dp) :: v
    v = 30.0_dp * t * t * (t - 1.0_dp) * (t - 1.0_dp)
  end function suave_d

  ! Ruido de valor periodico com gradiente analitico.
  ! Repete a cada "periodo" celulas, entao fecha nas bordas do tile.
  pure subroutine ruido_grad(u, v, periodo, semente, canal, valor, du, dv)
    real(dp), intent(in) :: u, v
    integer(c_int64_t), intent(in) :: periodo, semente, canal
    real(dp), intent(out) :: valor, du, dv
    real(dp) :: fx, fy, dfx, dfy, a, b, c, d, tu, tv
    integer(c_int64_t) :: ix, iy, ix1, iy1
    ix = floor(u, c_int64_t); iy = floor(v, c_int64_t)
    tu = u - real(ix, dp); tv = v - real(iy, dp)
    fx = suave(tu); fy = suave(tv)
    dfx = suave_d(tu); dfy = suave_d(tv)
    ix1 = ix + 1_c_int64_t; iy1 = iy + 1_c_int64_t
    a = hash2(modulo(ix, periodo), modulo(iy, periodo), semente, canal)
    b = hash2(modulo(ix1, periodo), modulo(iy, periodo), semente, canal)
    c = hash2(modulo(ix, periodo), modulo(iy1, periodo), semente, canal)
    d = hash2(modulo(ix1, periodo), modulo(iy1, periodo), semente, canal)
    valor = a + (b - a) * fx + (c - a) * fy + (a - b - c + d) * fx * fy
    du = ((b - a) + (a - b - c + d) * fy) * dfx
    dv = ((c - a) + (a - b - c + d) * fx) * dfy
  end subroutine ruido_grad

  ! fBm periodico com gradiente analitico pela regra da cadeia.
  pure subroutine fbm_grad(u, v, periodo, semente, canal, oitavas, valor, du, dv)
    real(dp), intent(in) :: u, v
    integer(c_int64_t), intent(in) :: periodo, semente, canal
    integer, intent(in) :: oitavas
    real(dp), intent(out) :: valor, du, dv
    real(dp) :: amp, soma, escala, val_i, du_i, dv_i
    integer(c_int64_t) :: per
    integer :: i
    valor = 0.0_dp; du = 0.0_dp; dv = 0.0_dp
    amp = 0.5_dp; soma = 0.0_dp; per = periodo
    do i = 1, oitavas
      escala = real(per, dp)
      call ruido_grad(u * escala, v * escala, per, semente, &
                      canal + int(i, c_int64_t), val_i, du_i, dv_i)
      valor = valor + amp * val_i
      du = du + amp * escala * du_i
      dv = dv + amp * escala * dv_i
      soma = soma + amp; amp = amp * 0.5_dp; per = per * 2_c_int64_t
    end do
    valor = valor / soma; du = du / soma; dv = dv / soma
  end subroutine fbm_grad

  pure function limitar(v) result(r)
    real(dp), intent(in) :: v
    real(dp) :: r
    r = min(1.0_dp, max(0.0_dp, v))
  end function limitar

  ! Byte RGBA a partir de valor 0 a 1, sem depender de overflow
  ! na conversao para integer(1): int(200, 1) e comportamento que
  ! a norma nao promete e compilador de SPARC nao precisa imitar
  ! o do x86. Subtrair 256 acima de 127 da o mesmo padrao de bits
  ! em complemento de dois, que e o que o buffer espera, em
  ! qualquer endian, porque cada canal e um byte so.
  pure function byte_rgba(v) result(b)
    real(dp), intent(in) :: v
    integer(1) :: b
    integer :: n
    n = int(limitar(v) * 255.0_dp)
    if (n > 127) n = n - 256
    b = int(n, 1)
  end function byte_rgba

  ! Normal codificada em 0 a 1 antes do byte, mesma regra.
  pure function byte_normal(v) result(b)
    real(dp), intent(in) :: v
    integer(1) :: b
    b = byte_rgba(v * 0.5_dp + 0.5_dp)
  end function byte_normal

  ! Dimensao que cabe no indice de 32 bits e no orcamento de
  ! qualquer CPU alvo, de 32 ou 64 bits: lado ate 16384 e area
  ! ate 64 Mpix, conta em 64 bits antes de alocar ou indexar.
  pure function dimensao_ok(largura, altura_px) result(ok)
    integer(c_int), intent(in) :: largura, altura_px
    logical :: ok
    ok = largura > 0_c_int .and. altura_px > 0_c_int .and. &
         largura <= 16384_c_int .and. altura_px <= 16384_c_int .and. &
         int(largura, c_int64_t) * int(altura_px, c_int64_t) <= &
           67108864_c_int64_t
  end function dimensao_ok

  pure subroutine misturar(r, g, b, r2, g2, b2, t)
    real(dp), intent(inout) :: r, g, b
    real(dp), intent(in) :: r2, g2, b2, t
    real(dp) :: tt
    tt = limitar(t)
    r = r + (r2 - r) * tt; g = g + (g2 - g) * tt; b = b + (b2 - b) * tt
  end subroutine misturar

  pure function faixa(x, a, b) result(v)
    real(dp), intent(in) :: x, a, b
    real(dp) :: v, t
    t = limitar((x - a) / max(1.0e-12_dp, b - a))
    v = t * t * (3.0_dp - 2.0_dp * t)
  end function faixa

  ! Voronoi periodico no tile: devolve distancia ao centro mais
  ! perto, ao segundo e um hash estavel da celula vencedora. A
  ! diferenca das distancias e a rachadura entre placas, torroes
  ! e aglomerados de copa, sem grade reta visivel porque o centro
  ! de cada celula e sorteado por hash.
  pure subroutine voronoi_tile(u, v, nx, ny, semente, canal, d1, d2, id)
    real(dp), intent(in) :: u, v
    integer, intent(in) :: nx, ny
    integer(c_int64_t), intent(in) :: semente, canal
    real(dp), intent(out) :: d1, d2, id
    real(dp) :: px, py, cx, cy, dx, dy, dist, jx, jy
    integer :: ix, iy, ox, oy, mx, my
    px = u * real(nx, dp); py = v * real(ny, dp)
    ix = floor(px); iy = floor(py)
    d1 = 1.0e9_dp; d2 = 1.0e9_dp; id = 0.0_dp
    do oy = -1, 1
      do ox = -1, 1
        mx = modulo(ix + ox, nx); my = modulo(iy + oy, ny)
        jx = hash2(int(mx, c_int64_t), int(my, c_int64_t), semente, canal)
        jy = hash2(int(mx, c_int64_t), int(my, c_int64_t), semente, canal + 1_c_int64_t)
        cx = real(ix + ox, dp) + 0.12_dp + 0.76_dp * jx
        cy = real(iy + oy, dp) + 0.12_dp + 0.76_dp * jy
        dx = (px - cx) / real(nx, dp)
        dy = (py - cy) / real(ny, dp)
        dist = sqrt(dx * dx + dy * dy)
        if (dist < d1) then
          d2 = d1; d1 = dist
          id = hash2(int(mx, c_int64_t), int(my, c_int64_t), semente, canal + 2_c_int64_t)
        else if (dist < d2) then
          d2 = dist
        end if
      end do
    end do
  end subroutine voronoi_tile

  ! Campo de um material no tile unitario periodico. Devolve cor
  ! forte declarada, altura relativa e gradiente dessa altura em
  ! relacao a u e v. Tres escalas de ruido com deformacao de
  ! dominio quebram alinhamento e gradificacao: mancha grande,
  ! estrutura media e grao fino, mais o padrao proprio de cada
  ! material. Tudo periodico em u e v, o tile fecha nas bordas.
  pure subroutine material_campo(material, u, v, semente, fino, &
                                 r, g, b, altura, dhdu, dhdv, alfa)
    integer, intent(in) :: material
    real(dp), intent(in) :: u, v, fino
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: r, g, b, altura, dhdu, dhdv, alfa
    real(dp) :: macro, meso, micro, lixo1, lixo2
    real(dp) :: dmacro_u, dmacro_v, dmeso_u, dmeso_v
    real(dp) :: uu, vv, deform, padrao, rachadura, d1, d2, id
    real(dp) :: brilho, t
    integer(c_int64_t) :: canal
    canal = int(material * 101, c_int64_t)
    call fbm_grad(u, v, 4_c_int64_t, semente, canal + 11_c_int64_t, 4, &
                  macro, dmacro_u, dmacro_v)
    deform = 0.10_dp * (macro - 0.5_dp)
    uu = u + deform
    vv = v + 0.10_dp * (fbm_simples(u, v, semente, canal + 13_c_int64_t) - 0.5_dp)
    call fbm_grad(uu, vv, 16_c_int64_t, semente, canal + 17_c_int64_t, 4, &
                  meso, dmeso_u, dmeso_v)
    call ruido_grad(uu * 128.0_dp, vv * 128.0_dp, 128_c_int64_t, semente, &
                    canal + 19_c_int64_t, micro, lixo1, lixo2)
    micro = 0.5_dp + (micro - 0.5_dp) * limitar(fino)
    padrao = meso
    rachadura = 0.0_dp
    alfa = 1.0_dp
    altura = 0.55_dp * meso + 0.45_dp * micro
    select case (material)
    case (MAT_GRAMA)
      ! Fios inclinados pelo vento da mancha, tufos claros e
      ! manchas de terra onde o meso abre.
      padrao = 0.5_dp + 0.5_dp * sin(2.0_dp * PI * &
               (52.0_dp * uu + 11.0_dp * vv + 3.0_dp * macro))
      r = 0.10_dp; g = 0.48_dp; b = 0.14_dp
      call misturar(r, g, b, 0.42_dp, 0.78_dp, 0.20_dp, macro)
      call misturar(r, g, b, 0.68_dp, 0.92_dp, 0.30_dp, &
                    faixa(padrao, 0.62_dp, 0.95_dp) * 0.28_dp)
      call misturar(r, g, b, 0.45_dp, 0.32_dp, 0.16_dp, &
                    faixa(meso, 0.72_dp, 0.92_dp) * 0.45_dp)
      altura = 0.35_dp + 0.45_dp * padrao + 0.20_dp * micro
    case (MAT_TERRA)
      call voronoi_tile(uu, vv, 14, 14, semente, canal + 23_c_int64_t, d1, d2, id)
      rachadura = 1.0_dp - faixa(d2 - d1, 0.0_dp, 0.018_dp)
      r = 0.38_dp; g = 0.24_dp; b = 0.13_dp
      call misturar(r, g, b, 0.62_dp, 0.42_dp, 0.24_dp, macro)
      call misturar(r, g, b, 0.25_dp, 0.16_dp, 0.10_dp, rachadura * 0.7_dp)
      call misturar(r, g, b, 0.78_dp, 0.62_dp, 0.42_dp, &
                    faixa(micro, 0.78_dp, 0.96_dp) * 0.5_dp)
      altura = 0.25_dp + 0.55_dp * id + 0.20_dp * micro - 0.25_dp * rachadura
    case (MAT_AREIA)
      padrao = 0.5_dp + 0.5_dp * sin(2.0_dp * PI * &
               (9.0_dp * vv + 1.6_dp * macro + 0.7_dp * meso))
      r = 0.92_dp; g = 0.74_dp; b = 0.42_dp
      call misturar(r, g, b, 1.0_dp, 0.88_dp, 0.58_dp, padrao * 0.55_dp)
      call misturar(r, g, b, 0.72_dp, 0.52_dp, 0.30_dp, &
                    faixa(micro, 0.80_dp, 0.98_dp) * 0.35_dp)
      altura = 0.30_dp + 0.55_dp * padrao + 0.15_dp * micro
    case (MAT_PEDRA)
      call voronoi_tile(uu, vv, 9, 9, semente, canal + 29_c_int64_t, d1, d2, id)
      rachadura = 1.0_dp - faixa(d2 - d1, 0.0_dp, 0.014_dp)
      r = 0.42_dp; g = 0.46_dp; b = 0.52_dp
      call misturar(r, g, b, 0.66_dp, 0.70_dp, 0.74_dp, id)
      call misturar(r, g, b, 0.18_dp, 0.20_dp, 0.24_dp, rachadura * 0.8_dp)
      call misturar(r, g, b, 0.30_dp, 0.62_dp, 0.30_dp, &
                    faixa(macro, 0.68_dp, 0.90_dp) * 0.35_dp)
      altura = 0.20_dp + 0.65_dp * id + 0.15_dp * micro - 0.35_dp * rachadura
    case (MAT_ROCHA)
      call voronoi_tile(uu, vv, 7, 11, semente, canal + 31_c_int64_t, d1, d2, id)
      rachadura = 1.0_dp - faixa(d2 - d1, 0.0_dp, 0.012_dp)
      padrao = 0.5_dp + 0.5_dp * sin(2.0_dp * PI * &
               (13.0_dp * vv + 2.4_dp * macro))
      r = 0.40_dp; g = 0.34_dp; b = 0.30_dp
      call misturar(r, g, b, 0.68_dp, 0.56_dp, 0.44_dp, padrao * 0.6_dp)
      call misturar(r, g, b, 0.52_dp, 0.56_dp, 0.62_dp, macro * 0.45_dp)
      call misturar(r, g, b, 0.16_dp, 0.14_dp, 0.13_dp, rachadura * 0.75_dp)
      altura = 0.15_dp + 0.45_dp * padrao + 0.30_dp * id &
               + 0.10_dp * micro - 0.30_dp * rachadura
    case (MAT_NEVE)
      padrao = faixa(micro, 0.93_dp, 0.995_dp)
      r = 0.88_dp; g = 0.94_dp; b = 1.0_dp
      call misturar(r, g, b, 0.62_dp, 0.80_dp, 0.98_dp, &
                    faixa(meso, 0.55_dp, 0.90_dp) * 0.45_dp)
      call misturar(r, g, b, 1.0_dp, 1.0_dp, 1.0_dp, padrao)
      altura = 0.45_dp + 0.40_dp * macro + 0.15_dp * meso
    case (MAT_TRONCO)
      padrao = 0.5_dp + 0.5_dp * sin(2.0_dp * PI * &
               (26.0_dp * uu + 3.0_dp * macro + 1.2_dp * meso))
      rachadura = faixa(padrao, 0.78_dp, 0.97_dp)
      r = 0.36_dp; g = 0.22_dp; b = 0.13_dp
      call misturar(r, g, b, 0.58_dp, 0.38_dp, 0.22_dp, meso)
      call misturar(r, g, b, 0.18_dp, 0.11_dp, 0.07_dp, rachadura * 0.8_dp)
      call misturar(r, g, b, 0.28_dp, 0.55_dp, 0.26_dp, &
                    faixa(macro, 0.70_dp, 0.92_dp) * 0.40_dp)
      altura = 0.25_dp + 0.60_dp * padrao + 0.15_dp * micro
    case (MAT_COPA)
      call voronoi_tile(uu, vv, 22, 22, semente, canal + 37_c_int64_t, d1, d2, id)
      rachadura = 1.0_dp - faixa(d2 - d1, 0.0_dp, 0.020_dp)
      r = 0.08_dp; g = 0.42_dp; b = 0.16_dp
      call misturar(r, g, b, 0.30_dp, 0.72_dp, 0.24_dp, id)
      call misturar(r, g, b, 0.62_dp, 0.92_dp, 0.34_dp, &
                    faixa(micro, 0.68_dp, 0.96_dp) * 0.55_dp)
      call misturar(r, g, b, 0.05_dp, 0.24_dp, 0.12_dp, rachadura * 0.38_dp)
      altura = 0.20_dp + 0.60_dp * id + 0.20_dp * micro - 0.20_dp * rachadura
    case default
      ! Folha: celulas alongadas com nervura no centro e borda
      ! escura, verde forte com amarelo na ponta sorteada.
      call voronoi_tile(uu, vv, 11, 20, semente, canal + 41_c_int64_t, d1, d2, id)
      rachadura = 1.0_dp - faixa(d2 - d1, 0.0_dp, 0.016_dp)
      t = faixa(d1, 0.0_dp, 0.035_dp)
      r = 0.14_dp; g = 0.62_dp; b = 0.20_dp
      call misturar(r, g, b, 0.48_dp, 0.88_dp, 0.26_dp, id)
      call misturar(r, g, b, 0.82_dp, 0.96_dp, 0.42_dp, (1.0_dp - t) * 0.55_dp)
      call misturar(r, g, b, 0.07_dp, 0.34_dp, 0.14_dp, rachadura * 0.7_dp)
      altura = 0.30_dp + 0.45_dp * (1.0_dp - t) + 0.25_dp * micro
      ! Alfa da folha: zero no vao entre celulas, um dentro da
      ! folha. Recorte no 3D sem apagar a folha geometrica dela.
      alfa = faixa(d2 - d1, 0.0015_dp, 0.009_dp)
    end select
    brilho = 0.82_dp + 0.36_dp * micro
    r = limitar(r * brilho); g = limitar(g * brilho); b = limitar(b * brilho)
    altura = limitar(altura)
    ! Gradiente derivado das escalas do campo: macro e meso com
    ! derivada analitica do fbm, padrao entra pela altura media.
    dhdu = 0.45_dp * dmeso_u + 0.20_dp * dmacro_u
    dhdv = 0.45_dp * dmeso_v + 0.20_dp * dmacro_v
  end subroutine material_campo

  pure function fbm_simples(u, v, semente, canal) result(valor)
    real(dp), intent(in) :: u, v
    integer(c_int64_t), intent(in) :: semente, canal
    real(dp) :: valor, lixo1, lixo2
    call fbm_grad(u, v, 4_c_int64_t, semente, canal, 3, valor, lixo1, lixo2)
  end function fbm_simples

  ! Textura de material com cor e normal, tile fechando nas
  ! bordas. escala_m e o lado fisico do tile: normal sai do
  ! gradiente da altura convertido para metros.
  subroutine gerar_material(material, semente, largura, altura_px, &
                            escala_m, saida_cor, saida_normal, status)
    integer(c_int), intent(in) :: material, largura, altura_px
    integer(c_int64_t), intent(in) :: semente
    real(c_float), intent(in) :: escala_m
    type(c_ptr), intent(in) :: saida_cor, saida_normal
    integer(c_int), intent(out) :: status
    integer(1), pointer :: pc(:), pn(:)
    integer :: x, y, idx
    real(dp) :: u, v, r, g, b, alt, dhdu, dhdv, alfa, nx, ny, nz, inv, forca
    status = 0_c_int
    if (material < 1_c_int .or. material > 9_c_int .or. &
        .not. dimensao_ok(largura, altura_px) .or. &
        escala_m <= 0.0_c_float) then
      status = 1_c_int; return
    end if
    call c_f_pointer(saida_cor, pc, &
      [int(largura, c_int64_t) * int(altura_px, c_int64_t) * 4_c_int64_t])
    call c_f_pointer(saida_normal, pn, &
      [int(largura, c_int64_t) * int(altura_px, c_int64_t) * 4_c_int64_t])
    forca = 0.35_dp / max(0.25_dp, real(escala_m, dp))
    !$omp parallel do schedule(static) collapse(2) &
    !$omp& private(x, y, idx, u, v, r, g, b, alt, dhdu, dhdv, alfa, nx, ny, nz, inv) &
    !$omp& if(int(largura, c_int64_t) * int(altura_px, c_int64_t) > 16384_c_int64_t)
    do y = 0, altura_px - 1
      do x = 0, largura - 1
        u = (real(x, dp) + 0.5_dp) / real(largura, dp)
        v = (real(y, dp) + 0.5_dp) / real(altura_px, dp)
        call material_campo(int(material), u, v, semente, 1.0_dp, &
                            r, g, b, alt, dhdu, dhdv, alfa)
        idx = (y * largura + x) * 4
        pc(idx + 1) = byte_rgba(r)
        pc(idx + 2) = byte_rgba(g)
        pc(idx + 3) = byte_rgba(b)
        pc(idx + 4) = byte_rgba(alfa)
        nx = -dhdu * forca; ny = -dhdv * forca; nz = 1.0_dp
        inv = 1.0_dp / sqrt(nx * nx + ny * ny + nz * nz)
        pn(idx + 1) = byte_normal(nx * inv)
        pn(idx + 2) = byte_normal(ny * inv)
        pn(idx + 3) = byte_normal(nz * inv)
        pn(idx + 4) = int(-1, 1)
      end do
    end do
    !$omp end parallel do
  end subroutine gerar_material

  ! Limite de nucleos do OpenMP: quem chama escolhe fracao ou
  ! numero absoluto e o nucleo aplica em todos os lacos paralelos
  ! de geracao, ceu, sombra, fluxo e material. GPU e processo
  ! externo nao sao limitados por aqui, declarado no EET.
  ! Sem OpenMP as diretivas !$omp viram comentario e o laco roda
  ! serial, que e o caminho do EeePC de um nucleo e de qualquer
  ! compilador Fortran sem OpenMP. So o modulo omp_lib precisava
  ! de guarda: com ISHTAR_SEM_OPENMP definido na compilacao, o
  ! nucleo nem tenta importar. O build define isso quando o
  ! OpenMP nao compila ou quando ISHTAR_OPENMP=0.
  subroutine definir_nucleos(n, aplicado)
#ifndef ISHTAR_SEM_OPENMP
    use omp_lib, only: omp_set_num_threads, omp_get_max_threads
#endif
    integer, intent(in) :: n
    integer, intent(out) :: aplicado
    nucleos_omp = max(1, n)
#ifdef ISHTAR_SEM_OPENMP
    aplicado = 1
    nucleos_omp = 1
#else
    call omp_set_num_threads(nucleos_omp)
    aplicado = omp_get_max_threads()
    nucleos_omp = aplicado
#endif
  end subroutine definir_nucleos

  function nucleos_atual() result(n)
#ifndef ISHTAR_SEM_OPENMP
    use omp_lib, only: omp_get_max_threads
#endif
    integer :: n
#ifdef ISHTAR_SEM_OPENMP
    n = 1
#else
    n = omp_get_max_threads()
#endif
  end function nucleos_atual

  ! Tetos do perfil de hardware: panorama, vagas e estrelas.
  ! Reduzir vagas libera o panorama das vagas excedentes na hora,
  ! para a memoria voltar antes da proxima geracao.
  subroutine definir_limites(pano_w, pano_vagas, estrelas)
    integer, intent(in) :: pano_w, pano_vagas, estrelas
    integer :: slot
    limite_pano_w = max(128, min(4096, pano_w))
    limite_pano_vagas = max(1, min(4, pano_vagas))
    limite_estrelas = max(0, min(60000, estrelas))
    do slot = limite_pano_vagas + 1, 4
      if (allocated(astro_panos(slot)%dados)) &
        deallocate(astro_panos(slot)%dados)
      astro_panos(slot)%w = 0
      astro_panos(slot)%h = 0
    end do
    if (astro_pano_atual > limite_pano_vagas) astro_pano_atual = 0
  end subroutine definir_limites

  ! Campo de altura do tipo com gradiente analitico.
  ! Modelagem suave h = s(f) com s a quintica, derivada pela cadeia.
  pure subroutine altura_grad(u, v, semente, h, dhdu, dhdv)
    real(dp), intent(in) :: u, v
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: h, dhdu, dhdv
    real(dp) :: f, dfdu, dfdv, ds
    call fbm_grad(u, v, 8_c_int64_t, semente, 11_c_int64_t, 5, f, dfdu, dfdv)
    h = suave(f)
    ds = suave_d(f)
    dhdu = ds * dfdu; dhdv = ds * dfdv
  end subroutine altura_grad

  ! Cor de tipo procedural. Limiares e cores: escolha artistica.
  ! Devolve tambem altura e gradiente para a iluminacao nao reavaliar.
  pure subroutine cor_do_tipo(u, v, semente, r, g, b, h, dhdu, dhdv)
    real(dp), intent(in) :: u, v
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: r, g, b, h, dhdu, dhdv
    real(dp) :: umid, detalhe, incl, lixo1, lixo2
    call altura_grad(u, v, semente, h, dhdu, dhdv)
    call fbm_grad(u, v, 4_c_int64_t, semente, 23_c_int64_t, 4, umid, lixo1, lixo2)
    call fbm_grad(u, v, 32_c_int64_t, semente, 37_c_int64_t, 3, detalhe, lixo1, lixo2)
    incl = sqrt(dhdu * dhdu + dhdv * dhdv)
    if (h < 0.42_dp) then
      r = 0.05_dp; g = 0.25_dp; b = 0.45_dp
      call misturar(r, g, b, 0.15_dp, 0.45_dp, 0.60_dp, h / 0.42_dp)
    else if (h < 0.46_dp) then
      r = 0.85_dp; g = 0.76_dp; b = 0.52_dp
    else if (h < 0.82_dp) then
      r = 0.25_dp; g = 0.55_dp; b = 0.22_dp
      call misturar(r, g, b, 0.08_dp, 0.32_dp, 0.14_dp, umid)
    else if (h < 0.93_dp) then
      r = 0.45_dp; g = 0.40_dp; b = 0.36_dp
    else
      r = 0.95_dp; g = 0.96_dp; b = 0.98_dp
    end if
    if (incl > 6.0_dp .and. h >= 0.46_dp) then
      call misturar(r, g, b, 0.40_dp, 0.36_dp, 0.33_dp, &
                    min(1.0_dp, (incl - 6.0_dp) * 0.25_dp))
    end if
    r = r * (0.88_dp + 0.24_dp * detalhe)
    g = g * (0.88_dp + 0.24_dp * detalhe)
    b = b * (0.88_dp + 0.24_dp * detalhe)
  end subroutine cor_do_tipo

  ! Fase Rayleigh normalizada: integral em 4pi esterorradianos igual a 1.
  pure function fase_rayleigh(mu) result(p)
    real(dp), intent(in) :: mu
    real(dp) :: p
    p = 3.0_dp / (16.0_dp * PI) * (1.0_dp + mu * mu)
  end function fase_rayleigh

  ! Fase Mie de Cornette e Shanks, normalizada, assimetria g.
  pure function fase_mie(mu, g) result(p)
    real(dp), intent(in) :: mu, g
    real(dp) :: p, g2
    g2 = g * g
    p = 3.0_dp / (8.0_dp * PI) * (1.0_dp - g2) / (2.0_dp + g2) * &
        (1.0_dp + mu * mu) / (1.0_dp + g2 - 2.0_dp * g * mu)**1.5_dp
  end function fase_mie

  ! Massa de ar relativa de Kasten e Young 1989, zenite em radianos.
  pure function massa_de_ar(zenite_rad) result(am)
    real(dp), intent(in) :: zenite_rad
    real(dp) :: am, z_graus
    z_graus = min(max(zenite_rad, 0.0_dp), PI / 2.0_dp) * 180.0_dp / PI
    am = 1.0_dp / (cos(min(max(zenite_rad, 0.0_dp), PI / 2.0_dp)) + &
         0.50572_dp * (96.07995_dp - z_graus)**(-1.6364_dp))
  end function massa_de_ar

  pure subroutine densidades_atm(h, rho_r, rho_m, rho_o)
    real(dp), intent(in) :: h
    real(dp), intent(out) :: rho_r, rho_m, rho_o
    rho_r = exp(-h / ALTURA_R)
    rho_m = exp(-h / ALTURA_M)
    rho_o = max(0.0_dp, 1.0_dp - abs(h - 25.0_dp) / 15.0_dp)
  end subroutine densidades_atm

  pure function fase_hg(mu, g) result(p)
    real(dp), intent(in) :: mu, g
    real(dp) :: p
    p = (1.0_dp - g * g) / (4.0_dp * PI * (1.0_dp + g * g - 2.0_dp * g * mu)**1.5_dp)
  end function fase_hg

  pure function fase_nuvem(mu) result(p)
    real(dp), intent(in) :: mu
    real(dp) :: p
    p = fase_nuvem_ordem(mu, 0)
  end function fase_nuvem

  ! Fase por ordem de espalhamento, correcao dos amigos
  ! especialistas trazida por Mateus em 2026-12-29, credito
  ! generico: g_n = 0,8 * 0,5^n. Cada ordem espalha mais
  ! isotropico que a anterior. Os pesos 0,7 e 0,3 da fase
  ! original ficam, e o lobulo traseiro isotropiza na mesma
  ! razao, -0,3 * 0,5^n, para a integral continuar 1 em cada
  ! ordem. A ordem 0 reproduz a fase anterior exatamente.
  pure function fase_nuvem_ordem(mu, ordem) result(p)
    real(dp), intent(in) :: mu
    integer, intent(in) :: ordem
    real(dp) :: p, metade
    metade = 0.5_dp**max(0, ordem)
    p = 0.7_dp * fase_hg(mu, 0.8_dp * metade) + &
        0.3_dp * fase_hg(mu, -0.3_dp * metade)
  end function fase_nuvem_ordem

  ! Ruido azul deterministico por pixel, gradiente entrelacado
  ! de Jimenez: espectro azul aproximado, vizinhos com valores
  ! bem espalhados, sem tabela e sem rand. E a realizacao de
  ! azul(pixel) da correcao dos especialistas; a formula do
  ! jitter e a deles.
  pure function ruido_azul_pixel(x, y) result(v)
    integer, intent(in) :: x, y
    real(dp) :: v, t
    t = 0.06711056_dp * real(x, dp) + 0.00583715_dp * real(y, dp)
    t = t - floor(t)
    v = 52.9829189_dp * t
    v = v - floor(v)
  end function ruido_azul_pixel

  ! jitter = frac(azul(pixel) + 0,618034 * quadro), sequencia
  ! de baixa discrepancia na razao aurea: quadros seguidos, ou
  ! amostras seguidas do panorama estatico, cobrem o passo sem
  ! repetir o mesmo deslocamento.
  pure function jitter_quadro(azul, quadro) result(j)
    real(dp), intent(in) :: azul
    integer, intent(in) :: quadro
    real(dp) :: j
    j = azul + 0.618034_dp * real(max(0, quadro), dp)
    j = j - floor(j)
  end function jitter_quadro

  ! Acumulacao temporal L = L_ant + (L_novo - L_ant)/N, N
  ! quadros ou amostras acumulados. No panorama estatico em
  ! cache nao ha quadro seguinte nem reprojecao viavel, entao
  ! o equivalente deterministico e a mesma media corrida sobre
  ! N amostras com a sequencia de jitter acima, so perto do
  ! Sol, onde a fase para frente amplifica a granulacao. O
  ! teto e N igual a 12, dentro da faixa de 8 a 16 pedida,
  ! para nao borrar nuvem em movimento num uso por quadro
  ! futuro com reprojecao.
  pure function acumular_temporal(l_ant, l_novo, n) result(l)
    real(dp), intent(in) :: l_ant, l_novo
    integer, intent(in) :: n
    real(dp) :: l
    l = l_ant + (l_novo - l_ant) / real(max(1, n), dp)
  end function acumular_temporal

  ! Quantas amostras acumuladas perto do Sol, pelo cosseno mu
  ! entre vista e Sol. Longe do Sol uma amostra so, como
  ! antes, para o custo ficar onde a granulacao mora.
  pure function amostras_acumulacao(mu) result(n)
    real(dp), intent(in) :: mu
    integer :: n
    if (mu >= 0.97_dp) then
      n = 12
    else if (mu >= 0.90_dp) then
      n = 8
    else
      n = 1
    end if
  end function amostras_acumulacao

  ! Fracao do disco solar acima do horizonte, raio angular de
  ! 0,27 grau da receita: sol com elevacao maior que -0,27 grau
  ! ainda entra na soma, com o disco parcial em rampa suave.
  ! Acima de +0,27 grau vale 1 exato, o caminho de antes.
  pure function fracao_disco_sol(elev) result(f)
    real(dp), intent(in) :: elev
    real(dp) :: f, raio
    raio = 0.27_dp * PI / 180.0_dp
    f = suavizar3(-raio, raio, elev)
  end function fracao_disco_sol

  subroutine definir_visibilidade_sois(vk)
    real(dp), intent(in) :: vk(ASTRO_MAX_SOIS)
    vis_feixe_sol = max(0.0_dp, min(1.0_dp, vk))
  end subroutine definir_visibilidade_sois

  ! Luz direta somada por sol, receita dos amigos em 2026-12-29:
  ! Ld = rho/pi soma_k Ek Tatm,k Tnuvem,k Vk max(0, N.sk), com
  ! Vk a fracao do disco k visivel, sombra de terreno e copas
  ! daquele sol. Um sol so reduz a formula de antes.
  pure function luz_direta_sois(albedo, n_sois, e_sol, t_atm, &
                                t_nuvem, vis, ndotl) result(ld)
    real(dp), intent(in) :: albedo
    integer, intent(in) :: n_sois
    real(dp), intent(in) :: e_sol(:), t_atm(:), t_nuvem(:)
    real(dp), intent(in) :: vis(:), ndotl(:)
    real(dp) :: ld
    integer :: k
    ld = 0.0_dp
    do k = 1, n_sois
      ld = ld + e_sol(k) * t_atm(k) * t_nuvem(k) * vis(k) * &
           max(0.0_dp, ndotl(k))
    end do
    ld = albedo / PI * ld
  end function luz_direta_sois

  pure function sombra_terra(ponto, sol) result(v)
    real(dp), intent(in) :: ponto(3), sol(3)
    real(dp) :: v, ps
    ps = dot_product(ponto, sol)
    if (ps < 0.0_dp .and. ps * ps > dot_product(ponto, ponto) - R_TERRA * R_TERRA) then
      v = 0.0_dp
    else
      v = 1.0_dp
    end if
  end function sombra_terra

  ! Integral direta da extincao do ponto a altitude h, na direcao com
  ! cosseno de zenite mu, ate sair da atmosfera ou bater na Terra.
  pure subroutine profundidade_optica(h, mu, tau, passos)
    real(dp), intent(in) :: h, mu
    real(dp), intent(out) :: tau(3)
    integer, intent(in), optional :: passos
    integer :: n, i, c
    real(dp) :: r0, b, disc, t_fim, ds, t, hh, rho_r, rho_m, rho_o
    n = 256
    if (present(passos)) n = max(1, passos)
    r0 = R_TERRA + h
    b = r0 * mu
    disc = b * b - (r0 * r0 - R_ATM * R_ATM)
    t_fim = -b + sqrt(max(0.0_dp, disc))
    disc = b * b - (r0 * r0 - R_TERRA * R_TERRA)
    if (mu < 0.0_dp .and. disc > 0.0_dp) t_fim = min(t_fim, -b - sqrt(disc))
    tau = 0.0_dp
    if (t_fim <= 0.0_dp) return
    ds = t_fim / real(n, dp)
    do i = 1, n
      t = (real(i, dp) - 0.5_dp) * ds
      hh = sqrt(r0 * r0 + 2.0_dp * b * t + t * t) - R_TERRA
      call densidades_atm(hh, rho_r, rho_m, rho_o)
      do c = 1, 3
        tau(c) = tau(c) + (BETA_R(c) * rho_r + BETA_M_EXT * rho_m + &
                           BETA_O(c) * rho_o) * ds
      end do
    end do
  end subroutine profundidade_optica

  subroutine preparar_transmitancia()
    integer :: i, j
    real(dp) :: h, mu, tau(3)
    if (lut_pronta) return
    !$omp parallel do schedule(static) private(i, h, mu, tau)
    do j = 1, LUT_NMU
      ! Grade concentrada perto de mu=0, o limbo, onde tau varia rapido.
      mu = -1.0_dp + 2.0_dp * real(j - 1, dp) / real(LUT_NMU - 1, dp)
      mu = sign(mu * mu, mu)
      do i = 1, LUT_NH
        h = 60.0_dp * (real(i - 1, dp) / real(LUT_NH - 1, dp))**2
        call profundidade_optica(h, mu, tau, 32)
        lut_tau(:, i, j) = tau
      end do
    end do
    !$omp end parallel do
    lut_pronta = .true.
  end subroutine preparar_transmitancia

  subroutine tau_lut(h, mu, tau)
    real(dp), intent(in) :: h, mu
    real(dp), intent(out) :: tau(3)
    real(dp) :: fh, fmu, th, tmu
    integer :: ih, imu
    call preparar_transmitancia()
    fh = sqrt(max(0.0_dp, min(60.0_dp, h)) / 60.0_dp) * real(LUT_NH - 1, dp)
    fmu = max(-1.0_dp, min(1.0_dp, mu))
    fmu = (sign(sqrt(abs(fmu)), fmu) + 1.0_dp) * 0.5_dp * real(LUT_NMU - 1, dp)
    ih = min(LUT_NH - 2, int(fh)); imu = min(LUT_NMU - 2, int(fmu))
    th = fh - real(ih, dp); tmu = fmu - real(imu, dp)
    tau = (1.0_dp - th) * (1.0_dp - tmu) * lut_tau(:, ih + 1, imu + 1) + &
          th * (1.0_dp - tmu) * lut_tau(:, ih + 2, imu + 1) + &
          (1.0_dp - th) * tmu * lut_tau(:, ih + 1, imu + 2) + &
          th * tmu * lut_tau(:, ih + 2, imu + 2)
  end subroutine tau_lut

  subroutine transmitancia_lut(h, mu, trans)
    real(dp), intent(in) :: h, mu
    real(dp), intent(out) :: trans(3)
    real(dp) :: tau(3)
    call tau_lut(h, mu, tau)
    trans = exp(-tau)
  end subroutine transmitancia_lut

  pure function suavizar3(a, b, x) result(s)
    real(dp), intent(in) :: a, b, x
    real(dp) :: s, t
    t = max(0.0_dp, min(1.0_dp, (x - a) / (b - a)))
    s = t * t * (3.0_dp - 2.0_dp * t)
  end function suavizar3

  ! Ponto de orvalho de Magnus, T em graus C, UR de 0 a 1.
  pure function ponto_orvalho(t_c, ur) result(td)
    real(dp), intent(in) :: t_c, ur
    real(dp) :: td, gama
    gama = log(max(1.0e-6_dp, min(1.0_dp, ur))) + &
           17.62_dp * t_c / (243.12_dp + t_c)
    td = 243.12_dp * gama / (17.62_dp - gama)
  end function ponto_orvalho

  pure function base_convectiva_m(t_c, ur) result(z)
    real(dp), intent(in) :: t_c, ur
    real(dp) :: z
    z = 125.0_dp * (t_c - ponto_orvalho(t_c, ur))
  end function base_convectiva_m

  pure function cobertura_base(ur, urc) result(c)
    real(dp), intent(in) :: ur, urc
    real(dp) :: c
    if (ur > urc) then
      c = 1.0_dp - sqrt(max(0.0_dp, (1.0_dp - ur) / (1.0_dp - urc)))
    else
      c = 0.0_dp
    end if
  end function cobertura_base

  ! Topo de Cu e Cb pelo perfil simples dos especialistas,
  ! z em km, temperaturas em graus C:
  !   Tamb(z) = Ts - Gamma z
  !   Tp(z) = Ts - 9,8 z ate zLCL
  !   Tp(z) = Tp(zLCL) - 6 (z - zLCL) acima
  ! Topo e o primeiro z maior que zLCL com Tp menor que Tamb.
  ! No perfil como passado, a parcela chega ao zLCL com
  ! excesso de (9,8 - Gamma) zLCL sobre o ambiente e acima
  ! dele o excesso cai a (6 - Gamma) por km, entao o
  ! cruzamento e fechado:
  !   z_topo = zLCL + (9,8 - Gamma) zLCL / (6 - Gamma), Gamma < 6
  ! Esse excesso na base e a hipotese do perfil simples,
  ! declarada para auditoria: com o mesmo Ts dos dois lados
  ! sem excesso, a parcela ja chegaria fria ao zLCL. Gamma
  ! constante maior ou igual a 6: a parcela nunca para nesse
  ! perfil, e o topo bate no limite, inversao quando houver
  ! ou tropopausa perto de 15 km nos tropicos. O 6 K/km umido
  ! e media aproximada declarada, nao sondagem.
  ! inversao_km menor ou igual a zero quer dizer sem inversao.
  ! zLCL acima do limite devolve o limite, nunca topo absurdo
  ! abaixo da base nem acima do teto.
  pure function topo_convectivo_km(zlcl_km, gama, inversao_km, &
      teto_km) result(topo)
    real(dp), intent(in) :: zlcl_km, gama, inversao_km, teto_km
    real(dp) :: topo, limite
    limite = teto_km
    if (inversao_km > 0.0_dp) limite = min(limite, inversao_km)
    limite = max(limite, 0.0_dp)
    if (zlcl_km >= limite) then
      topo = limite
    else if (gama < 6.0_dp) then
      topo = zlcl_km + (9.8_dp - gama) * zlcl_km / (6.0_dp - gama)
      topo = min(topo, limite)
    else
      topo = limite
    end if
    topo = max(topo, min(zlcl_km, limite))
  end function topo_convectivo_km

  pure function tau_genero(genero) result(tau)
    integer, intent(in) :: genero
    real(dp) :: tau
    select case (genero)
    case (9); tau = 600.0_dp
    case (10); tau = 1800.0_dp
    case (1); tau = 3600.0_dp
    case default; tau = 7200.0_dp
    end select
  end function tau_genero

  pure function transicao_cobertura(c, alvo, dt, tau) result(nova)
    real(dp), intent(in) :: c, alvo, dt, tau
    real(dp) :: nova
    nova = c + (alvo - c) * (1.0_dp - exp(-max(0.0_dp, dt) / tau))
  end function transicao_cobertura

  function cobertura_estado(genero) result(c)
    integer, intent(in) :: genero
    real(dp) :: c
    c = cob_estado(genero)
  end function cobertura_estado

  function deslocamento_estado(genero, eixo) result(v)
    integer, intent(in) :: genero, eixo
    real(dp) :: v
    v = off_estado(eixo, genero)
  end function deslocamento_estado

  ! Define o tempo e avanca dt segundos simulados: cobertura anda
  ! para o alvo com o tau de cada genero, deslocamento acumula o
  ! vento da altura da camada, off = off + V(z) dt, nunca V t, e
  ! a forma anda com o tempo. reiniciar poe cobertura no alvo e
  ! zera deslocamento e forma, para preset novo em processo novo.
  subroutine definir_tempo_atm(t_c, ur_b, ur_m, ur_a, gama_b, gama_m, &
      gama_a, cape, subida, inversao, vento_b, vento_m, vento_a, &
      elev_sol, dt, reiniciar)
    real(dp), intent(in) :: t_c, ur_b, ur_m, ur_a
    real(dp), intent(in) :: gama_b, gama_m, gama_a, cape, subida
    real(dp), intent(in) :: vento_b(2), vento_m(2), vento_a(2)
    real(dp), intent(in) :: elev_sol, dt
    logical, intent(in) :: inversao, reiniciar
    real(dp) :: zlcl, vento_g(2), meio
    integer :: g
    tempo_ativo = .true.
    vento_camada(:, 1) = vento_b
    vento_camada(:, 2) = vento_m
    vento_camada(:, 3) = vento_a
    zlcl = base_convectiva_m(t_c, ur_b)
    cob_alvo = 0.0_dp
    zb_estado = GEN_ZB; zt_estado = GEN_ZT
    ! Ordem: 1 Ci, 2 Cc, 3 Cs, 4 Ac, 5 As, 6 Ns, 7 Sc, 8 St, 9 Cu, 10 Cb.
    if (ur_a > 0.7_dp .and. subida <= 0.05_dp) &
      cob_alvo(1) = cobertura_base(ur_a, 0.7_dp)
    if (ur_a > 0.7_dp .and. gama_a > 6.0_dp) &
      cob_alvo(2) = cobertura_base(ur_a, 0.7_dp)
    if (ur_a > 0.7_dp .and. gama_a <= 6.0_dp .and. subida > 0.0_dp) &
      cob_alvo(3) = cobertura_base(ur_a, 0.7_dp)
    if (ur_m > 0.7_dp .and. gama_m > 6.0_dp) &
      cob_alvo(4) = cobertura_base(ur_m, 0.7_dp)
    if (ur_m > 0.7_dp .and. gama_m <= 6.0_dp .and. subida > 0.0_dp) &
      cob_alvo(5) = cobertura_base(ur_m, 0.7_dp)
    if (ur_b > 0.85_dp .and. ur_m > 0.85_dp .and. subida > 0.0_dp) &
      cob_alvo(6) = min(cobertura_base(ur_b, 0.8_dp), &
                        cobertura_base(ur_m, 0.7_dp) + 0.3_dp)
    if (ur_b > 0.8_dp .and. inversao) &
      cob_alvo(7) = min(cobertura_base(ur_b, 0.8_dp), 0.7_dp)
    if (ur_b > 0.95_dp .and. gama_b <= 5.0_dp .and. &
        sqrt(vento_b(1)**2 + vento_b(2)**2) < 5.0_dp) &
      cob_alvo(8) = cobertura_base(ur_b, 0.8_dp)
    if (elev_sol > 0.05_dp .and. gama_b > 7.0_dp .and. zlcl < 3000.0_dp) &
      cob_alvo(9) = 0.35_dp * max(0.3_dp, min(1.0_dp, ur_b / 0.7_dp))
    if (cape > 1000.0_dp .and. ur_m > 0.5_dp) cob_alvo(10) = 0.3_dp
    zb_estado(9) = max(0.3_dp, min(3.0_dp, zlcl / 1000.0_dp))
    ! Topo pelo perfil simples da parcela, correcao dos
    ! especialistas: Gamma da camada media, 6 K/km umido medio
    ! aproximado. Cu fica limitado ao topo da tabela do
    ! genero, 2,5 km, porque sem CAPE de Cb a torre nao e Cu;
    ! Cb vai ate a tropopausa de cerca de 15 km quando Gamma
    ! maior ou igual a 6 e a parcela nao para no perfil. A
    ! inversao de entrada e so sim ou nao, sem altura, entao
    ! ela nao limita topo aqui: limite por inversao pede a
    ! altura dela na entrada, registrado como limite. CAPE
    ! continua decidindo se o Cb e candidato, nao mais o topo.
    zt_estado(9) = topo_convectivo_km(zb_estado(9), gama_m, &
                                      0.0_dp, GEN_ZT(9))
    zt_estado(9) = max(zt_estado(9), zb_estado(9) + 0.2_dp)
    zb_estado(10) = zb_estado(9)
    zt_estado(10) = topo_convectivo_km(zb_estado(10), gama_m, &
                                       0.0_dp, 15.0_dp)
    zt_estado(10) = max(zt_estado(10), zb_estado(10) + 0.5_dp)
    if (reiniciar) then
      cob_estado = cob_alvo
      off_estado = 0.0_dp
      tempo_forma = 0.0_dp
    end if
    do g = 1, N_GENEROS
      cob_estado(g) = transicao_cobertura(cob_estado(g), cob_alvo(g), &
                                          dt, tau_genero(g))
      meio = 0.5_dp * (zb_estado(g) + zt_estado(g))
      if (meio < 2.5_dp) then
        vento_g = vento_b
      else if (meio < 6.0_dp) then
        vento_g = vento_m
      else
        vento_g = vento_a
      end if
      if (g == 10) vento_g = 0.5_dp * (vento_b + vento_m)
      off_estado(:, g) = off_estado(:, g) + vento_g * dt / 1000.0_dp
    end do
    tempo_forma = tempo_forma + max(0.0_dp, dt)
  end subroutine definir_tempo_atm

  subroutine genero_info(genero, zb, zt, sigma, cobertura, escala, ruido, perfil)
    integer, intent(in) :: genero
    real(dp), intent(out) :: zb, zt, sigma, cobertura, escala(3)
    integer, intent(out) :: ruido, perfil
    zb = GEN_ZB(genero); zt = GEN_ZT(genero); sigma = GEN_SIGMA(genero)
    cobertura = GEN_COB(genero); escala = GEN_L(:, genero)
    if (tempo_ativo .and. tempo_render) then
      zb = zb_estado(genero); zt = zt_estado(genero)
      cobertura = cob_estado(genero)
    end if
    ruido = GEN_RUIDO(genero); perfil = GEN_PERFIL(genero)
  end subroutine genero_info

  pure function perfil_nuvem(genero, u) result(p)
    integer, intent(in) :: genero
    real(dp), intent(in) :: u
    real(dp) :: p
    select case (GEN_PERFIL(genero))
    case (2)
      p = suavizar3(0.0_dp, 0.07_dp, u) * (1.0_dp - suavizar3(0.2_dp, 1.0_dp, u))
    case (3)
      p = suavizar3(0.0_dp, 0.05_dp, u) * (1.0_dp - suavizar3(0.9_dp, 1.0_dp, u))
    case default
      p = suavizar3(0.0_dp, 0.1_dp, u) * (1.0_dp - suavizar3(0.9_dp, 1.0_dp, u))
    end select
  end function perfil_nuvem

  pure function hash3(ix, iy, iz, semente, canal) result(v)
    integer(c_int64_t), intent(in) :: ix, iy, iz, semente, canal
    real(dp) :: v
    integer(c_int) :: h
    h = int(ix, c_int) * 374761393_c_int + int(iy, c_int) * 668265263_c_int + &
        int(iz, c_int) * 1440662683_c_int + int(semente, c_int) * int(z'85EBCA6B', c_int) + &
        int(canal, c_int) * int(z'C2B2AE35', c_int)
    h = ieor(h, ishft(h, -13))
    h = h * 1274126177_c_int
    h = ieor(h, ishft(h, -16))
    v = real(iand(h, 16777215_c_int), dp) / 16777216.0_dp
  end function hash3

  pure function ruido3(x, y, z, semente, canal) result(v)
    real(dp), intent(in) :: x, y, z
    integer(c_int64_t), intent(in) :: semente, canal
    real(dp) :: v, fx, fy, fz, c000, c100, c010, c110, c001, c101, c011, c111
    integer(c_int64_t) :: ix, iy, iz
    ix = floor(x, c_int64_t); iy = floor(y, c_int64_t); iz = floor(z, c_int64_t)
    fx = suavizar3(0.0_dp, 1.0_dp, x - real(ix, dp))
    fy = suavizar3(0.0_dp, 1.0_dp, y - real(iy, dp))
    fz = suavizar3(0.0_dp, 1.0_dp, z - real(iz, dp))
    c000 = hash3(ix, iy, iz, semente, canal)
    c100 = hash3(ix + 1, iy, iz, semente, canal)
    c010 = hash3(ix, iy + 1, iz, semente, canal)
    c110 = hash3(ix + 1, iy + 1, iz, semente, canal)
    c001 = hash3(ix, iy, iz + 1, semente, canal)
    c101 = hash3(ix + 1, iy, iz + 1, semente, canal)
    c011 = hash3(ix, iy + 1, iz + 1, semente, canal)
    c111 = hash3(ix + 1, iy + 1, iz + 1, semente, canal)
    v = ((c000 + (c100 - c000) * fx) * (1.0_dp - fy) + &
         (c010 + (c110 - c010) * fx) * fy) * (1.0_dp - fz) + &
        ((c001 + (c101 - c001) * fx) * (1.0_dp - fy) + &
         (c011 + (c111 - c011) * fx) * fy) * fz
  end function ruido3

  pure function fbm3(x, y, z, semente, canal) result(v)
    real(dp), intent(in) :: x, y, z
    integer(c_int64_t), intent(in) :: semente, canal
    real(dp) :: v
    v = fbm3_n(x, y, z, semente, canal, 5)
  end function fbm3

  pure function fbm3_n(x, y, z, semente, canal, oitavas) result(v)
    real(dp), intent(in) :: x, y, z
    integer(c_int64_t), intent(in) :: semente, canal
    integer, intent(in) :: oitavas
    real(dp) :: v, amp, escala, soma
    integer :: n
    v = 0.0_dp; amp = 0.5_dp; escala = 1.0_dp; soma = 0.0_dp
    do n = 0, oitavas - 1
      v = v + amp * ruido3(x * escala, y * escala, z * escala, &
                           semente, canal + int(n, c_int64_t))
      soma = soma + amp
      amp = amp * 0.5_dp; escala = escala * 2.0_dp
    end do
    v = v / soma
  end function fbm3_n

  pure function worley3(x, y, z, semente, canal) result(v)
    real(dp), intent(in) :: x, y, z
    integer(c_int64_t), intent(in) :: semente, canal
    real(dp) :: v, dx, dy, dz, dist2
    integer(c_int64_t) :: ix, iy, iz, jx, jy, jz
    ix = floor(x, c_int64_t); iy = floor(y, c_int64_t); iz = floor(z, c_int64_t)
    v = huge(1.0_dp)
    do jz = iz - 1, iz + 1
      do jy = iy - 1, iy + 1
        do jx = ix - 1, ix + 1
          block
            real(dp) :: hv
            hv = hash3(jx, jy, jz, semente, canal)
            dx = real(jx, dp) + hv - x
            dy = real(jy, dp) + (hv * 251.0_dp - floor(hv * 251.0_dp)) - y
            dz = real(jz, dp) + (hv * 65521.0_dp - floor(hv * 65521.0_dp)) - z
          end block
          dist2 = dx * dx + dy * dy + dz * dz
          if (dist2 < v) v = dist2
        end do
      end do
    end do
    v = sqrt(v)
  end function worley3

  ! Densidade relativa da nuvem no ponto local (x, h, z) em km, com h
  ! altitude. Fora da camada devolve zero. sigma_ext sai em 1/km.
  subroutine densidade_nuvem(genero, x, h, z, semente, tempo, rho, sigma_ext)
    integer, intent(in) :: genero
    real(dp), intent(in) :: x, h, z, tempo
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: rho, sigma_ext
    real(dp) :: zb, zt, sigma, cobertura, escala(3), u, q(3), f, w, n, cob_u
    real(dp) :: px, pz, pegada, feicao
    integer :: ruido, perfil, oitavas
    rho = 0.0_dp; sigma_ext = 0.0_dp
    if (genero < 1 .or. genero > N_GENEROS) return
    call genero_info(genero, zb, zt, sigma, cobertura, escala, ruido, perfil)
    if (h < zb .or. h > zt) return
    if (cobertura <= 0.001_dp) return
    u = (h - zb) / (zt - zb)
    ! Oitavas menores que o pixel saem: pegada do pixel na nuvem
    ! pela distancia ao observador, feicao da oitava escala/2^n.
    pegada = pixel_rad * sqrt(x * x + z * z + (h - OBS_ALT)**2)
    oitavas = 5
    do while (oitavas > 2)
      feicao = min(escala(1), escala(3)) / real(2**(oitavas - 1), dp)
      if (feicao >= pegada) exit
      oitavas = oitavas - 1
    end do
    if (tempo_ativo .and. tempo_render) then
      px = x - off_estado(1, genero)
      pz = z - off_estado(2, genero)
      if (genero == 1) then
        ! Cauda do cirrus: cristal cai a vq 0,5 m/s no cisalhamento
        ! entre o topo e a media da camada, deslocamento em km.
        px = px + (vento_camada(1, 3) - &
          0.5_dp * (vento_camada(1, 2) + vento_camada(1, 3))) * &
          (zt - h) / 0.5_dp
        pz = pz + (vento_camada(2, 3) - &
          0.5_dp * (vento_camada(2, 2) + vento_camada(2, 3))) * &
          (zt - h) / 0.5_dp
      end if
      q = [px / escala(1), h / escala(2) + &
           tempo_forma / (4.0_dp * tau_genero(genero)), pz / escala(3)]
    else
      ! Deriva com o tempo: escolha de apresentacao declarada, 36 km/h.
      q = [(x - tempo * 0.01_dp) / escala(1), h / escala(2), z / escala(3)]
    end if
    select case (ruido)
    case (2)
      ! Realizacao do ruido G, ajuste de forma de 2026-12-28 a pedido
      ! de Mateus: a mistura original 0,5 fBm + 0,5 (1-Worley) em
      ! escala isotropica lia como bolinhas, porque Worley e celular
      ! e cada celula vira uma esfera de densidade. Algodao
      ! espatifado pede menos Worley, anisotropia com esticamento
      ! horizontal e achatamento vertical, deformacao de dominio no
      ! fBm e erosao fina nas bordas. As formulas dos especialistas
      ! nao mudam: tabela de generos, perfil, limiar de cobertura,
      ! sigma_ext, fase e integracao continuam os deles. O que muda
      ! e a realizacao do ruido, escolha de implementacao declarada.
      ! Generos de perfil plano mantem grao mais marcado, cumulo e
      ! Cb achatam mais.
      block
        real(dp) :: qg(3), warp, detalhe, peso_w, erosao
        if (perfil == 1) then
          qg = [0.85_dp * q(1), 0.90_dp * q(2), 0.85_dp * q(3)]
          peso_w = 0.38_dp; erosao = 0.08_dp
          ! Stratocumulus liso demais lia como stratus: mais peso
          ! de 1-Worley quebra a camada em rolos, ajuste de 2026-12-29.
          if (genero == 7) peso_w = 0.55_dp
        else if (perfil == 3) then
          ! Cb e torre: achata menos que cumulo para nao fechar o ceu.
          qg = [0.70_dp * q(1), 0.85_dp * q(2), 0.70_dp * q(3)]
          peso_w = 0.28_dp; erosao = 0.12_dp
        else
          qg = [0.52_dp * q(1), 0.62_dp * q(2), 0.52_dp * q(3)]
          peso_w = 0.22_dp; erosao = 0.16_dp
        end if
        warp = fbm3_n(0.45_dp * qg(1), 0.45_dp * qg(2), &
                    0.45_dp * qg(3), semente, 97_c_int64_t, 2)
        f = fbm3_n(qg(1) + 1.1_dp * (warp - 0.5_dp), qg(2), &
                 qg(3) + 0.7_dp * (warp - 0.5_dp), semente, 71_c_int64_t, oitavas)
        w = worley3(qg(1), qg(2), qg(3), semente, 83_c_int64_t)
        ! Celula de Worley menor que a pegada do pixel pontilha o
        ! horizonte: peso cai com a distancia, fBm assume.
        peso_w = peso_w * min(1.0_dp, escala(1) / max(4.0_dp * pegada, 1.0e-9_dp))
        n = (1.0_dp - peso_w) * f + peso_w * (1.0_dp - w)
        detalhe = fbm3_n(3.1_dp * qg(1), 2.3_dp * qg(2), &
                       3.1_dp * qg(3), semente, 103_c_int64_t, 2)
        n = n - erosao * detalhe * (1.0_dp - n)
        ! Recalibra media e contraste da realizacao para a cobertura
        ! da tabela continuar valendo: sem isso menos Worley e a
        ! erosao derrubam a cauda acima do limiar 1-C.
        if (genero == 7) then
          n = 0.60_dp + 1.30_dp * (n - 0.462_dp)
        else if (perfil == 1) then
          n = 0.475_dp + 1.00_dp * (n - 0.462_dp)
        else if (perfil == 3) then
          n = 0.475_dp + 1.05_dp * (n - 0.455_dp)
        else
          n = 0.475_dp + 1.22_dp * (n - 0.448_dp)
        end if
      end block
    case (3)
      f = fbm3_n(0.5_dp * q(1), 0.5_dp * q(2), 0.5_dp * q(3), semente, 97_c_int64_t, oitavas)
      n = fbm3_n(q(1) + 2.0_dp * f, q(2), q(3), semente, 71_c_int64_t, oitavas)**2
    case default
      n = fbm3_n(q(1), q(2), q(3), semente, 71_c_int64_t, oitavas)
    end select
    cob_u = cobertura
    if (perfil == 3) cob_u = cobertura * (1.0_dp + 0.8_dp * &
                             suavizar3(0.7_dp, 0.9_dp, u))
    rho = max(0.0_dp, min(1.0_dp, (n - (1.0_dp - cob_u)) / cob_u)) * &
          perfil_nuvem(genero, u)
    sigma_ext = sigma * rho
  end subroutine densidade_nuvem

  ! Segmentos do raio dentro da casca esferica da camada, limitados
  ! pela Terra e pelo topo da atmosfera. Devolve ate dois segmentos.
  pure subroutine segmentos_camada(origem, direcao, zb, zt, seg, nseg)
    real(dp), intent(in) :: origem(3), direcao(3), zb, zt
    real(dp), intent(out) :: seg(2, 2)
    integer, intent(out) :: nseg
    real(dp) :: b, c, disc, raizes(4), t_max, pontos(6), meio, hh
    integer :: i, j, np
    b = dot_product(origem, direcao)
    c = dot_product(origem, origem)
    disc = b * b - (c - R_ATM * R_ATM)
    t_max = -b + sqrt(max(0.0_dp, disc))
    disc = b * b - (c - R_TERRA * R_TERRA)
    if (disc > 0.0_dp .and. -b - sqrt(disc) > 0.0_dp) &
      t_max = min(t_max, -b - sqrt(disc))
    raizes = -1.0_dp
    disc = b * b - (c - (R_TERRA + zb)**2)
    if (disc >= 0.0_dp) then
      raizes(1) = -b - sqrt(disc); raizes(2) = -b + sqrt(disc)
    end if
    disc = b * b - (c - (R_TERRA + zt)**2)
    if (disc >= 0.0_dp) then
      raizes(3) = -b - sqrt(disc); raizes(4) = -b + sqrt(disc)
    end if
    pontos = [0.0_dp, t_max, raizes]
    do i = 1, 5
      do j = i + 1, 6
        if (pontos(j) < pontos(i)) then
          meio = pontos(i); pontos(i) = pontos(j); pontos(j) = meio
        end if
      end do
    end do
    seg = 0.0_dp; nseg = 0
    do i = 1, 5
      if (pontos(i + 1) <= max(0.0_dp, pontos(i))) cycle
      if (pontos(i) >= t_max) cycle
      meio = 0.5_dp * (max(0.0_dp, pontos(i)) + min(t_max, pontos(i + 1)))
      hh = sqrt(c + 2.0_dp * b * meio + meio * meio) - R_TERRA
      if (hh >= zb .and. hh <= zt .and. nseg < 2) then
        nseg = nseg + 1
        seg(1, nseg) = max(0.0_dp, pontos(i))
        seg(2, nseg) = min(t_max, pontos(i + 1))
      end if
    end do
    np = nseg
    if (np == 0) seg = 0.0_dp
  end subroutine segmentos_camada

  ! ================= Astronomia =================
  ! Equacoes da receita dos amigos de Mateus, credito generico.
  ! Referencial inercial equatorial: y e o polo norte do planeta,
  ! x e z o plano equatorial. Orbita prograde gira de x para -z
  ! vista do polo. Direcao local do panorama: x leste, y cima,
  ! z sul, a mesma convencao de elevacao e azimute do ceu.

  ! Kepler: M = 2 pi (t - t0)/P, E - e sen E = M por Newton,
  ! r = a (1 - e cos E) e nu pela forma estavel em atan2,
  ! equivalente a 2 atan(sqrt((1+e)/(1-e)) tan(E/2)).
  pure function kepler_e(anomalia_media, excentricidade) result(e_anom)
    real(dp), intent(in) :: anomalia_media, excentricidade
    real(dp) :: e_anom, m, e, delta
    integer :: i
    e = max(0.0_dp, min(0.95_dp, excentricidade))
    m = modulo(anomalia_media + PI, 2.0_dp * PI) - PI
    if (e < 0.8_dp) then
      e_anom = m + e * sin(m)
    else
      e_anom = PI
    end if
    do i = 1, 60
      delta = (e_anom - e * sin(e_anom) - m) / (1.0_dp - e * cos(e_anom))
      e_anom = e_anom - delta
      if (abs(delta) < 1.0e-15_dp) exit
    end do
  end function kepler_e

  ! Posicao orbital no referencial inercial. a na unidade de quem
  ! chama, UA para planeta e sois e km para luas. Periodo e t0 em
  ! dias, angulos em radianos: inclinacao ao plano equatorial,
  ! nodo e argumento do periastro.
  pure subroutine orbita_posicao(a, e, periodo, t0, incl, nodo, argp, &
                                 t, pos, r, nu)
    real(dp), intent(in) :: a, e, periodo, t0, incl, nodo, argp, t
    real(dp), intent(out) :: pos(3), r, nu
    real(dp) :: m_anom, e_anom, xp, yp
    real(dp) :: n_dir(3), m_dir(3), q_dir(3), p_dir(3), qq_dir(3)
    m_anom = 2.0_dp * PI * (t - t0) / max(periodo, 1.0e-9_dp)
    e_anom = kepler_e(m_anom, e)
    r = a * (1.0_dp - e * cos(e_anom))
    nu = 2.0_dp * atan2(sqrt(1.0_dp + e) * sin(0.5_dp * e_anom), &
                        sqrt(max(0.0_dp, 1.0_dp - e)) * cos(0.5_dp * e_anom))
    xp = r * cos(nu); yp = r * sin(nu)
    n_dir = [cos(nodo), 0.0_dp, -sin(nodo)]
    m_dir = [-sin(nodo), 0.0_dp, -cos(nodo)]
    q_dir = cos(incl) * m_dir + sin(incl) * [0.0_dp, 1.0_dp, 0.0_dp]
    p_dir = cos(argp) * n_dir + sin(argp) * q_dir
    qq_dir = -sin(argp) * n_dir + cos(argp) * q_dir
    pos = xp * p_dir + yp * qq_dir
  end subroutine orbita_posicao

  ! Rotacao do planeta: 2 pi t/Tdia mais a fase declarada.
  pure function rotacao_planeta(t_dias, dia_horas, fase) result(theta)
    real(dp), intent(in) :: t_dias, dia_horas, fase
    real(dp) :: theta
    theta = 2.0_dp * PI * t_dias * 24.0_dp / max(dia_horas, 0.1_dp) + fase
  end function rotacao_planeta

  ! Base local leste, cima e sul no referencial inercial, para a
  ! latitude e a rotacao dadas. A inclinacao do eixo entra na
  ! inclinacao da orbita do planeta ao plano equatorial, entao a
  ! declinacao do sol varia com a estacao sem termo extra.
  pure subroutine base_local(lat, rotacao, leste, cima, sul)
    real(dp), intent(in) :: lat, rotacao
    real(dp), intent(out) :: leste(3), cima(3), sul(3)
    real(dp) :: meridiano(3), norte(3)
    meridiano = [cos(rotacao), 0.0_dp, -sin(rotacao)]
    leste = [-sin(rotacao), 0.0_dp, -cos(rotacao)]
    cima = cos(lat) * meridiano + sin(lat) * [0.0_dp, 1.0_dp, 0.0_dp]
    norte = -sin(lat) * meridiano + cos(lat) * [0.0_dp, 1.0_dp, 0.0_dp]
    sul = -norte
  end subroutine base_local

  pure function direcao_local(dir_inercial, lat, rotacao) result(local)
    real(dp), intent(in) :: dir_inercial(3), lat, rotacao
    real(dp) :: local(3), leste(3), cima(3), sul(3)
    call base_local(lat, rotacao, leste, cima, sul)
    local = [dot_product(dir_inercial, leste), &
             dot_product(dir_inercial, cima), &
             dot_product(dir_inercial, sul)]
  end function direcao_local

  pure function direcao_inercial(dir_local, lat, rotacao) result(inercial)
    real(dp), intent(in) :: dir_local(3), lat, rotacao
    real(dp) :: inercial(3), leste(3), cima(3), sul(3)
    call base_local(lat, rotacao, leste, cima, sul)
    inercial = dir_local(1) * leste + dir_local(2) * cima + &
               dir_local(3) * sul
  end function direcao_inercial

  ! Irradiancia de um sol a distancia r em UA: E proporcional a
  ! L/r^2, normalizada para E_SOL com L igual a 1 e r igual a 1,
  ! a mesma escala da atmosfera existente.
  pure function irradiancia_sol(luminosidade, dist_ua) result(irrad)
    real(dp), intent(in) :: luminosidade, dist_ua
    real(dp) :: irrad
    irrad = E_SOL * max(luminosidade, 0.0_dp) / &
            max(dist_ua, 0.01_dp)**2
  end function irradiancia_sol

  ! Cor de Planck nos canais 610, 550 e 465 nm da receita,
  ! B proporcional a lambda^-5/(exp(hc/(lambda k T)) - 1),
  ! normalizada pelo maior canal. hc/k em nm K.
  pure subroutine cor_planck(temp_k, cor)
    real(dp), intent(in) :: temp_k
    real(dp), intent(out) :: cor(3)
    real(dp), parameter :: LAMBDA(3) = [610.0_dp, 550.0_dp, 465.0_dp]
    real(dp) :: t, x
    integer :: c
    t = max(800.0_dp, min(60000.0_dp, temp_k))
    do c = 1, 3
      x = 1.438776877e7_dp / (LAMBDA(c) * t)
      cor(c) = LAMBDA(c)**(-5) / (exp(min(x, 60.0_dp)) - 1.0_dp)
    end do
    cor = cor / maxval(cor)
  end subroutine cor_planck

  ! Magnitude amostrada da receita: m = 6,5 + 2 log10(rand), com
  ! rand em (0,1] e piso de magnitude declarado para a cauda.
  pure function magnitude_amostra(rand) result(m)
    real(dp), intent(in) :: rand
    real(dp) :: m
    m = 6.5_dp + 2.0_dp * log10(max(rand, 1.0e-5_dp))
    m = max(m, -1.5_dp)
  end function magnitude_amostra

  ! Fluxo relativo da magnitude: F proporcional a 10^(-0,4 m).
  pure function fluxo_magnitude(m) result(f)
    real(dp), intent(in) :: m
    real(dp) :: f
    f = 10.0_dp**(-0.4_dp * m)
  end function fluxo_magnitude

  ! Fracao iluminada da lua vista do planeta: cheia oposta ao
  ! sol, nova na direcao do sol e quarto perpendicular.
  pure function fase_lua_fracao(dir_lua, dir_sol) result(f)
    real(dp), intent(in) :: dir_lua(3), dir_sol(3)
    real(dp) :: f
    f = 0.5_dp * (1.0_dp - max(-1.0_dp, min(1.0_dp, &
                   dot_product(dir_lua, dir_sol))))
  end function fase_lua_fracao

  ! Fracao da area do disco do sol coberta pelo disco da lua,
  ! discos planos de raios angulares dados e separacao angular
  ! entre centros, aproximacao de angulo pequeno declarada.
  pure function eclipse_disco(separacao, raio_sol, raio_lua) result(f)
    real(dp), intent(in) :: separacao, raio_sol, raio_lua
    real(dp) :: f, d, a1, a2, a3
    d = abs(separacao)
    if (raio_sol <= 0.0_dp .or. raio_lua <= 0.0_dp) then
      f = 0.0_dp
    else if (d >= raio_sol + raio_lua) then
      f = 0.0_dp
    else if (d <= abs(raio_lua - raio_sol)) then
      if (raio_lua >= raio_sol) then
        f = 1.0_dp
      else
        f = (raio_lua / raio_sol)**2
      end if
    else
      a1 = raio_sol**2 * acos(max(-1.0_dp, min(1.0_dp, &
           (d * d + raio_sol**2 - raio_lua**2) / (2.0_dp * d * raio_sol))))
      a2 = raio_lua**2 * acos(max(-1.0_dp, min(1.0_dp, &
           (d * d + raio_lua**2 - raio_sol**2) / (2.0_dp * d * raio_lua))))
      a3 = 0.5_dp * sqrt(max(0.0_dp, (-d + raio_sol + raio_lua) * &
           (d + raio_sol - raio_lua) * (d - raio_sol + raio_lua) * &
           (d + raio_sol + raio_lua)))
      f = (a1 + a2 - a3) / (PI * raio_sol**2)
    end if
    f = max(0.0_dp, min(1.0_dp, f))
  end function eclipse_disco

  ! Exposicao do fundo: de dia a radiancia do zenite e ordens de
  ! grandeza acima da estrela fraca e o fundo some na exposicao
  ! do ceu, sem apagar sol nem lua, que nao passam por aqui.
  pure function exposicao_fundo(lum_zenite) result(f)
    real(dp), intent(in) :: lum_zenite
    real(dp) :: f
    f = 0.004_dp / (0.004_dp + max(lum_zenite, 0.0_dp))
  end function exposicao_fundo

  ! Composicao da receita: L = Lceu + Tatm Tnuvem Lastros, com o
  ! fundo exposto e ocluido pela lua e os corpos opacos por cima.
  ! Nuvem opaca, Tnuvem igual a 0, zera os astros exatamente.
  pure subroutine compor_astros(l_ceu, t_atm, t_nuvem, l_fundo, &
                                l_corpos, cobertura_lua, exposicao, &
                                l_total)
    real(dp), intent(in) :: l_ceu(3), t_atm(3), t_nuvem
    real(dp), intent(in) :: l_fundo(3), l_corpos(3)
    real(dp), intent(in) :: cobertura_lua, exposicao
    real(dp), intent(out) :: l_total(3)
    l_total = l_ceu + t_atm * t_nuvem * &
      ((1.0_dp - cobertura_lua) * exposicao * l_fundo + l_corpos)
  end subroutine compor_astros

  ! Densidade da galaxia da receita, r e z em kpc: disco
  ! exponencial com bracos espirais logaritmicos de passo 13
  ! graus, rho = exp(-r/2,6) exp(-|z|/0,3) (1 + 0,8 cos(2
  ! (theta - ln r/tan 13 graus))).
  pure function galaxia_densidade(r_kpc, z_kpc, theta) result(rho)
    real(dp), intent(in) :: r_kpc, z_kpc, theta
    real(dp) :: rho, r
    r = max(r_kpc, 0.05_dp)
    rho = exp(-r / 2.6_dp) * exp(-abs(z_kpc) / 0.3_dp) * &
      (1.0_dp + 0.8_dp * cos(2.0_dp * (theta - &
       log(r) / tan(13.0_dp * PI / 180.0_dp))))
    rho = max(rho, 0.0_dp)
  end function galaxia_densidade

  logical function astronomia_ativa()
    astronomia_ativa = astro_ativo
  end function astronomia_ativa

  subroutine limpar_astronomia()
    vis_feixe_sol = 1.0_dp
    astro_ativo = .false.
    astro_n_sois = 0
    astro_n_luas = 0
  end subroutine limpar_astronomia

  ! Define a astronomia a partir do vetor achatado da ABI, layout
  ! versao 1 documentado no Rust: cabecalho de 16 valores, depois
  ! 10 por sol e 9 por lua. Calcula o estado dos corpos e a
  ! exposicao do fundo pelo zenite com todos os sois.
  subroutine definir_astronomia(params, n_params, status)
    integer, intent(in) :: n_params
    real(dp), intent(in) :: params(n_params)
    integer, intent(out) :: status
    real(dp) :: pos_planeta(3), pos(3), rel(3), r_orb, nu
    real(dp) :: zenite(3), rad_zenite(3), lum
    integer :: i, j, base
    status = 0
    if (n_params < 16) then
      status = 1; return
    end if
    astro_t_dias = params(1)
    astro_lat = params(2)
    astro_incl_eixo = params(3)
    astro_dia_horas = params(4)
    astro_fase_rot = params(5)
    astro_planeta = params(6:12)
    astro_n_sois = int(params(13))
    astro_n_luas = int(params(14))
    astro_n_estrelas = int(params(15))
    astro_ganho_estrelas = params(16)
    if (n_params < 16 + 4 + astro_n_sois * 10 + astro_n_luas * 9) then
      status = 1; return
    end if
    astro_ganho_galaxia = params(17)
    astro_ganho_nebulosa = params(18)
    astro_escala_disco_sol = params(19)
    astro_escala_disco_lua = params(20)
    ! Editor de ceu no fim do vetor, opcional para ABI antiga:
    ! ganho luar, exposicao manual e forca da cor artistica.
    astro_ganho_luar = 1.0_dp
    exposicao_manual = 1.0_dp
    cor_forte = 1.0_dp
    if (n_params >= 23 + astro_n_sois * 10 + astro_n_luas * 9) then
      astro_ganho_luar = max(0.0_dp, params(21 + astro_n_sois * 10 + &
                                            astro_n_luas * 9))
      exposicao_manual = max(0.05_dp, min(20.0_dp, &
        params(22 + astro_n_sois * 10 + astro_n_luas * 9)))
      cor_forte = max(0.0_dp, min(1.0_dp, &
        params(23 + astro_n_sois * 10 + astro_n_luas * 9)))
    end if
    if (astro_n_sois < 1 .or. astro_n_sois > ASTRO_MAX_SOIS .or. &
        astro_n_luas < 0 .or. astro_n_luas > ASTRO_MAX_LUAS .or. &
        astro_planeta(1) <= 0.0_dp .or. astro_planeta(3) <= 0.0_dp .or. &
        abs(astro_lat) > PI / 2.0_dp .or. astro_dia_horas <= 0.0_dp) then
      status = 2; return
    end if
    astro_sois = 0.0_dp; astro_luas = 0.0_dp
    do i = 1, astro_n_sois
      base = 20 + (i - 1) * 10
      astro_sois(:, i) = params(base + 1:base + 10)
      if (astro_sois(3, i) <= 0.0_dp .or. astro_sois(8, i) < 0.0_dp) then
        status = 2; return
      end if
    end do
    do i = 1, astro_n_luas
      base = 20 + astro_n_sois * 10 + (i - 1) * 9
      astro_luas(:, i) = params(base + 1:base + 9)
      if (astro_luas(1, i) <= 0.0_dp .or. astro_luas(3, i) <= 0.0_dp) then
        status = 2; return
      end if
    end do
    astro_n_estrelas = max(0, min(60000, astro_n_estrelas))
    astro_rotacao = rotacao_planeta(astro_t_dias, astro_dia_horas, &
                                    astro_fase_rot)
    call orbita_posicao(astro_planeta(1), astro_planeta(2), &
      astro_planeta(3), astro_planeta(4), astro_planeta(5), &
      astro_planeta(6), astro_planeta(7), astro_t_dias, &
      pos_planeta, r_orb, nu)
    do i = 1, astro_n_sois
      call orbita_posicao(astro_sois(1, i), astro_sois(2, i), &
        astro_sois(3, i), astro_sois(4, i), astro_sois(5, i), &
        astro_sois(6, i), astro_sois(7, i), astro_t_dias, pos, r_orb, nu)
      rel = pos - pos_planeta
      sol_dist_ua(i) = max(sqrt(dot_product(rel, rel)), 1.0e-6_dp)
      sol_dir_local(:, i) = direcao_local(rel / sol_dist_ua(i), &
                                          astro_lat, astro_rotacao)
      sol_irrad_bruta(i) = irradiancia_sol(astro_sois(8, i), &
                                           sol_dist_ua(i))
      call cor_planck(astro_sois(9, i), sol_cor(:, i))
      sol_raio_ang(i) = asin(min(1.0_dp, astro_sois(10, i) / &
                                 (sol_dist_ua(i) * UA_KM)))
      sol_eclipse(i) = 0.0_dp
    end do
    do i = 1, astro_n_luas
      call orbita_posicao(astro_luas(1, i), astro_luas(2, i), &
        astro_luas(3, i), astro_luas(4, i), astro_luas(5, i), &
        astro_luas(6, i), astro_luas(7, i), astro_t_dias, pos, r_orb, nu)
      lua_dist_km(i) = max(sqrt(dot_product(pos, pos)), 1.0_dp)
      lua_dir_local(:, i) = direcao_local(pos / lua_dist_km(i), &
                                          astro_lat, astro_rotacao)
      lua_raio_ang(i) = asin(min(1.0_dp, astro_luas(8, i) / &
                                 lua_dist_km(i)))
      lua_fase(i) = fase_lua_fracao(lua_dir_local(:, i), &
                                    sol_dir_local(:, 1))
      ! Sombra do planeta na lua: separacao ao ponto antissolar
      ! contra o raio angular do planeta visto da lua, penumbra
      ! suave entre umbra e borda. Raio do planeta declarado
      ! 6371 km, o mesmo R_TERRA da atmosfera em km.
      block
        real(dp) :: sep, raio_planeta
        sep = acos(max(-1.0_dp, min(1.0_dp, &
              -dot_product(lua_dir_local(:, i), sol_dir_local(:, 1)))))
        raio_planeta = asin(min(1.0_dp, R_TERRA / lua_dist_km(i)))
        lua_sombra(i) = 1.0_dp - suavizar3( &
          max(raio_planeta - sol_raio_ang(1), 0.0_dp), &
          raio_planeta + sol_raio_ang(1), sep)
      end block
    end do
    do i = 1, astro_n_sois
      do j = 1, astro_n_luas
        block
          real(dp) :: sep
          sep = acos(max(-1.0_dp, min(1.0_dp, &
                dot_product(sol_dir_local(:, i), lua_dir_local(:, j)))))
          sol_eclipse(i) = min(1.0_dp, sol_eclipse(i) + &
            eclipse_disco(sep, sol_raio_ang(i), lua_raio_ang(j)))
        end block
      end do
      sol_irrad(i) = sol_irrad_bruta(i) * (1.0_dp - sol_eclipse(i))
    end do
    astro_ativo = .true.
    call preparar_transmitancia()
    zenite = [0.0_dp, 1.0_dp, 0.0_dp]
    call radiancia_ceu(zenite, sol_dir_local(:, 1), 0, &
                       astro_semente, 0.0_dp, 32, 1, rad_zenite)
    lum = 0.2126_dp * rad_zenite(1) + 0.7152_dp * rad_zenite(2) + &
          0.0722_dp * rad_zenite(3)
    astro_exposicao = exposicao_fundo(lum)
  end subroutine definir_astronomia

  ! Estado dos corpos para quem chama, vetor achatado: cabecalho
  ! n_sois, n_luas, exposicao e rotacao, depois 12 por sol e 12
  ! por lua, layout documentado no Rust.
  subroutine estado_astronomia(saida, max_saida, conta)
    integer, intent(in) :: max_saida
    real(dp), intent(out) :: saida(max_saida)
    integer, intent(out) :: conta
    integer :: i, base
    saida = 0.0_dp
    conta = 4 + astro_n_sois * 12 + astro_n_luas * 12
    if (.not. astro_ativo .or. max_saida < conta) then
      conta = 0; return
    end if
    saida(1) = real(astro_n_sois, dp)
    saida(2) = real(astro_n_luas, dp)
    saida(3) = astro_exposicao
    saida(4) = astro_rotacao
    do i = 1, astro_n_sois
      base = 4 + (i - 1) * 12
      saida(base + 1:base + 3) = sol_dir_local(:, i)
      saida(base + 4) = asin(max(-1.0_dp, min(1.0_dp, &
                             sol_dir_local(2, i))))
      saida(base + 5) = atan2(sol_dir_local(3, i), sol_dir_local(1, i))
      saida(base + 6) = sol_dist_ua(i)
      saida(base + 7) = sol_irrad(i)
      saida(base + 8) = sol_raio_ang(i)
      saida(base + 9:base + 11) = sol_cor(:, i)
      saida(base + 12) = sol_eclipse(i)
    end do
    do i = 1, astro_n_luas
      base = 4 + astro_n_sois * 12 + (i - 1) * 12
      saida(base + 1:base + 3) = lua_dir_local(:, i)
      saida(base + 4) = asin(max(-1.0_dp, min(1.0_dp, &
                             lua_dir_local(2, i))))
      saida(base + 5) = atan2(lua_dir_local(3, i), lua_dir_local(1, i))
      saida(base + 6) = lua_dist_km(i)
      saida(base + 7) = lua_raio_ang(i)
      saida(base + 8) = lua_fase(i)
      saida(base + 9) = astro_luas(9, i)
      saida(base + 10) = lua_sombra(i)
    end do
  end subroutine estado_astronomia

  subroutine cache_panorama_astros(acertos, faltas)
    integer, intent(out) :: acertos, faltas
    acertos = astro_pano_acertos
    faltas = astro_pano_faltas
  end subroutine cache_panorama_astros

  ! Base galactica fixa no referencial inercial: centro e polo
  ! declarados, ortonormalizados aqui. A orientacao e escolha de
  ! apresentacao para a faixa cruzar o ceu dos presets.
  subroutine base_galactica(e1, e2, e3)
    real(dp), intent(out) :: e1(3), e2(3), e3(3)
    e3 = [0.445_dp, 0.741_dp, -0.503_dp]
    e3 = e3 / sqrt(dot_product(e3, e3))
    e1 = [-0.311_dp, -0.399_dp, -0.863_dp]
    e1 = e1 - dot_product(e1, e3) * e3
    e1 = e1 / sqrt(dot_product(e1, e1))
    e2 = [e3(2) * e1(3) - e3(3) * e1(2), &
          e3(3) * e1(1) - e3(1) * e1(3), &
          e3(1) * e1(2) - e3(2) * e1(1)]
  end subroutine base_galactica

  ! Fundo inercial numa direcao: galaxia integrada ao longo do
  ! raio com poeira exp(-tau) modulada por ruido, mais tres
  ! nebulosas esfericas integradas frente a tras com
  ! L += T cor rho ds e T *= exp(-kappa rho ds). Cores da
  ! receita: hidrogenio vermelho, oxigenio verde azulado e
  ! reflexao azul. Observador a 8 kpc do centro, declarado.
  subroutine fundo_inercial(d, semente, fundo)
    real(dp), intent(in) :: d(3)
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: fundo(3)
    real(dp) :: e1(3), e2(3), e3(3), dg(3), p(3), cor(3)
    real(dp) :: s, ds, r, tau, rho, rho_poeira, bulbo
    integer :: i, k
    fundo = 0.0_dp
    if (astro_ganho_galaxia > 0.0_dp) then
      call base_galactica(e1, e2, e3)
      dg = [dot_product(d, e1), dot_product(d, e2), dot_product(d, e3)]
      ds = 0.6_dp; tau = 0.0_dp
      do i = 1, 40
        s = (real(i, dp) - 0.5_dp) * ds
        p = [-8.0_dp, 0.0_dp, 0.0_dp] + s * dg
        if ((p(3) > 2.2_dp .and. dg(3) > 0.0_dp) .or. &
            (p(3) < -2.2_dp .and. dg(3) < 0.0_dp)) exit
        r = sqrt(p(1)**2 + p(2)**2)
        rho = galaxia_densidade(r, p(3), atan2(p(2), p(1)))
        ! Halo difuso artistico declarado sobre a formula: sem
        ! ele a faixa sai fina demais no panorama, medido na
        ! amostra. A densidade da receita continua em
        ! galaxia_densidade, validada como passada.
        rho = rho + 0.55_dp * exp(-r / 4.5_dp) * &
              exp(-abs(p(3)) / 1.6_dp)
        if (rho <= 1.0e-5_dp) cycle
        rho_poeira = exp(-r / 3.5_dp) * exp(-abs(p(3)) / 0.12_dp)
        if (rho_poeira > 0.01_dp) then
          tau = tau + 0.30_dp * rho_poeira * ds * (0.35_dp + &
            0.65_dp * ruido3(p(1) * 0.9_dp, p(2) * 0.9_dp, &
                             p(3) * 2.0_dp, semente, 71_c_int64_t))
        end if
        bulbo = exp(-r / 1.2_dp)
        cor = bulbo * [1.0_dp, 0.70_dp, 0.36_dp] + &
              (1.0_dp - bulbo) * [0.52_dp, 0.74_dp, 1.15_dp]
        fundo = fundo + astro_ganho_galaxia * rho * exp(-tau) * &
                cor * ds
      end do
    end if
    if (astro_ganho_nebulosa > 0.0_dp) then
      block
        real(dp), parameter :: CENTROS(3, 3) = reshape([ &
          -0.338_dp, -0.780_dp, -0.526_dp, &
          0.253_dp, 0.210_dp, -0.945_dp, &
          0.386_dp, 0.824_dp, -0.415_dp], [3, 3])
        real(dp), parameter :: CORES(3, 3) = reshape([ &
          1.0_dp, 0.14_dp, 0.38_dp, &
          0.06_dp, 1.0_dp, 0.82_dp, &
          0.28_dp, 0.46_dp, 1.0_dp], [3, 3])
        real(dp) :: centro(3), c_pos(3), q(3), pp(3), trans, rho_n
        real(dp) :: b, disc, t0, t1, passo, warp
        integer :: passo_i
        do k = 1, 3
          centro = CENTROS(:, k)
          centro = centro / sqrt(dot_product(centro, centro))
          if (dot_product(d, centro) < cos(0.17_dp)) cycle
          c_pos = 10.0_dp * centro
          b = dot_product(c_pos, d)
          disc = b * b - (100.0_dp - 1.82_dp)
          if (disc <= 0.0_dp) cycle
          t0 = b - sqrt(disc); t1 = b + sqrt(disc)
          passo = (t1 - t0) / 24.0_dp
          trans = 1.0_dp
          do passo_i = 1, 24
            p = (t0 + (real(passo_i, dp) - 0.5_dp) * passo) * d
            q = (p - c_pos) / 1.35_dp
            pp = q * 2.3_dp + real(k * 7, dp)
            warp = fbm3_n(pp(1), pp(2), pp(3), semente, &
                          73_c_int64_t + k, 4)
            rho_n = max(0.0_dp, fbm3_n(pp(1) + warp, pp(2) + warp, &
                        pp(3) + warp, semente, 79_c_int64_t + k, 4) &
                        - 0.5_dp) * exp(-2.0_dp * dot_product(q, q))
            fundo = fundo + trans * CORES(:, k) * rho_n * &
                    (passo / 1.35_dp) * astro_ganho_nebulosa
            trans = trans * exp(-2.2_dp * rho_n * passo / 1.35_dp)
            if (trans < 0.01_dp) exit
          end do
        end do
      end block
    end if
  end subroutine fundo_inercial

  ! Panorama inercial do fundo em cache, chave completa de
  ! semente, tamanho, ganhos e numero de estrelas. Rotacao,
  ! latitude e tempo nao entram na chave: o fundo e inercial e
  ! quem gira e a amostragem. Estrelas uniformes na esfera por
  ! hash deterministico, magnitude e temperatura da receita com
  ! maioria fria por T = 3000 + 27000 u^3, cor de Planck e fluxo
  ! 10^(-0,4 m) com ganho artistico declarado.
  subroutine preparar_panorama_astros(semente, largura_render)
    integer(c_int64_t), intent(in) :: semente
    integer, intent(in) :: largura_render
    integer :: w, h, x, y, i, c, slot, despejo
    real(dp) :: chave(4), phi, theta, d(3), fundo(3)
    real(dp) :: u1, u2, u3, u4, m, temp_k, fluxo, cor(3), px, py
    integer :: x0, y0
    real(dp) :: fx, fy
    if (.not. astro_ativo) return
    astro_semente = semente
    w = min(limite_pano_w, max(min(512, limite_pano_w), largura_render))
    h = w / 2
    chave = [astro_ganho_estrelas, astro_ganho_galaxia, &
             astro_ganho_nebulosa, &
             real(min(astro_n_estrelas, limite_estrelas), dp)]
    astro_pano_relogio = astro_pano_relogio + 1
    do slot = 1, limite_pano_vagas
      if (allocated(astro_panos(slot)%dados) .and. &
          astro_panos(slot)%w == w .and. &
          astro_panos(slot)%semente == semente .and. &
          all(astro_panos(slot)%chave == chave)) then
        astro_pano_acertos = astro_pano_acertos + 1
        astro_pano_atual = slot
        astro_panos(slot)%uso = astro_pano_relogio
        return
      end if
    end do
    astro_pano_faltas = astro_pano_faltas + 1
    despejo = 1
    do slot = 1, limite_pano_vagas
      if (.not. allocated(astro_panos(slot)%dados)) then
        despejo = slot
        exit
      end if
      if (astro_panos(slot)%uso < astro_panos(despejo)%uso) &
        despejo = slot
    end do
    slot = despejo
    astro_pano_atual = slot
    if (allocated(astro_panos(slot)%dados)) &
      deallocate(astro_panos(slot)%dados)
    allocate(astro_panos(slot)%dados(3, w, h))
    astro_panos(slot)%w = w; astro_panos(slot)%h = h
    astro_panos(slot)%semente = semente
    astro_panos(slot)%chave = chave
    astro_panos(slot)%uso = astro_pano_relogio
    !$omp parallel do schedule(static) private(x, phi, theta, d, fundo)
    do y = 1, h
      theta = PI / 2.0_dp - PI * (real(y, dp) - 0.5_dp) / real(h, dp)
      do x = 1, w
        phi = ((real(x, dp) - 0.5_dp) / real(w, dp) - 0.5_dp) * &
              2.0_dp * PI
        d = [cos(theta) * cos(phi), sin(theta), cos(theta) * sin(phi)]
        call fundo_inercial(d, semente, fundo)
        astro_panos(slot)%dados(:, x, y) = real(fundo, real32)
      end do
    end do
    !$omp end parallel do
    do i = 1, min(astro_n_estrelas, limite_estrelas)
      u1 = hash2(int(i, c_int64_t), 1_c_int64_t, semente, 83_c_int64_t)
      u2 = hash2(int(i, c_int64_t), 2_c_int64_t, semente, 83_c_int64_t)
      u3 = hash2(int(i, c_int64_t), 3_c_int64_t, semente, 83_c_int64_t)
      u4 = hash2(int(i, c_int64_t), 4_c_int64_t, semente, 83_c_int64_t)
      d(2) = 2.0_dp * u1 - 1.0_dp
      phi = 2.0_dp * PI * u2
      d(1) = sqrt(max(0.0_dp, 1.0_dp - d(2)**2)) * cos(phi)
      d(3) = sqrt(max(0.0_dp, 1.0_dp - d(2)**2)) * sin(phi)
      m = magnitude_amostra(1.0_dp - u3)
      temp_k = 3000.0_dp + 27000.0_dp * u4**3
      call cor_planck(temp_k, cor)
      ! Dessaturacao artistica declarada: cor de Planck pura em
      ! estrela fraca vira pontilhado laranja no panorama.
      cor = 0.78_dp * cor + 0.22_dp
      fluxo = astro_ganho_estrelas * 0.55_dp * &
              fluxo_magnitude(m - 1.0_dp)
      px = (atan2(d(3), d(1)) / (2.0_dp * PI) + 0.5_dp) * &
           real(w, dp) - 0.5_dp
      py = acos(max(-1.0_dp, min(1.0_dp, d(2)))) / PI * &
           real(h, dp) - 0.5_dp
      x0 = floor(px); y0 = floor(py)
      fx = px - real(x0, dp); fy = py - real(y0, dp)
      do c = 1, 3
        block
          integer :: xx, yy, dx, dy
          real(dp) :: peso
          do dy = 0, 1
            yy = min(h, max(1, y0 + dy + 1))
            do dx = 0, 1
              xx = modulo(x0 + dx, w) + 1
              peso = (merge(1.0_dp - fx, fx, dx == 0)) * &
                     (merge(1.0_dp - fy, fy, dy == 0))
              astro_panos(slot)%dados(c, xx, yy) = &
                astro_panos(slot)%dados(c, xx, yy) + &
                real(fluxo * cor(c) * peso, real32)
            end do
          end do
        end block
      end do
    end do
  end subroutine preparar_panorama_astros

  ! Radiancia dos astros numa direcao local: fundo amostrado do
  ! panorama inercial, discos dos sois com escurecimento de
  ! borda artistico e esferas das luas iluminadas por todos os
  ! sois, L = albedo/pi soma E max(0, N.s), com detalhe de
  ! superficie por fBm declarado. A lua e opaca e cobre fundo e
  ! sol atras dela pela cobertura devolvida.
  subroutine radiancia_astros(d, l_fundo, l_corpos, cobertura_lua)
    real(dp), intent(in) :: d(3)
    real(dp), intent(out) :: l_fundo(3), l_corpos(3), cobertura_lua
    real(dp) :: d_inercial(3), px, py, fx, fy, aa
    integer :: x0, y0, i, j, c
    l_fundo = 0.0_dp; l_corpos = 0.0_dp; cobertura_lua = 0.0_dp
    if (.not. astro_ativo) return
    if (astro_pano_atual >= 1 .and. &
        allocated(astro_panos(astro_pano_atual)%dados)) then
      d_inercial = direcao_inercial(d, astro_lat, astro_rotacao)
      px = (atan2(d_inercial(3), d_inercial(1)) / (2.0_dp * PI) + &
            0.5_dp) * real(astro_panos(astro_pano_atual)%w, dp) - 0.5_dp
      py = acos(max(-1.0_dp, min(1.0_dp, d_inercial(2)))) / PI * &
           real(astro_panos(astro_pano_atual)%h, dp) - 0.5_dp
      x0 = floor(px); y0 = floor(py)
      fx = px - real(x0, dp); fy = py - real(y0, dp)
      do c = 1, 3
        block
          integer :: xa, xb, ya, yb
          xa = modulo(x0, astro_panos(astro_pano_atual)%w) + 1
          xb = modulo(x0 + 1, astro_panos(astro_pano_atual)%w) + 1
          ya = min(astro_panos(astro_pano_atual)%h, max(1, y0 + 1))
          yb = min(astro_panos(astro_pano_atual)%h, max(1, y0 + 2))
          l_fundo(c) = (1.0_dp - fx) * (1.0_dp - fy) * &
              real(astro_panos(astro_pano_atual)%dados(c, xa, ya), dp) + &
            fx * (1.0_dp - fy) * &
              real(astro_panos(astro_pano_atual)%dados(c, xb, ya), dp) + &
            (1.0_dp - fx) * fy * &
              real(astro_panos(astro_pano_atual)%dados(c, xa, yb), dp) + &
            fx * fy * &
              real(astro_panos(astro_pano_atual)%dados(c, xb, yb), dp)
        end block
      end do
    end if
    aa = max(pixel_rad, 1.0e-4_dp) * 0.7_dp
    do i = 1, astro_n_sois
      block
        real(dp) :: sep, raio_vis, cob, borda
        sep = acos(max(-1.0_dp, min(1.0_dp, &
              dot_product(d, sol_dir_local(:, i)))))
        raio_vis = sol_raio_ang(i) * merge(1.0_dp, &
                   astro_escala_disco_sol, astro_fisico)
        if (sep < raio_vis + aa) then
          cob = 1.0_dp - suavizar3(raio_vis - aa, raio_vis + aa, sep)
          borda = 0.75_dp + 0.25_dp * sqrt(max(0.0_dp, &
                  1.0_dp - (sep / max(raio_vis, 1.0e-9_dp))**2))
          if (astro_fisico) then
            l_corpos = l_corpos + cob * borda * 0.35_dp * &
                       sol_irrad_bruta(i) * sol_cor(:, i)
          else
            ! Sol amarelo forte de apresentacao sobre a cor de
            ! Planck validada, que continua no estado e na luz.
            l_corpos = l_corpos + cob * borda * 0.50_dp * &
              sol_irrad_bruta(i) * sol_cor(:, i) * &
              [1.25_dp, 1.02_dp, 0.45_dp]
          end if
        end if
      end block
    end do
    do j = 1, astro_n_luas
      block
        real(dp) :: sep, raio_vis, cob, dist, raio_km_vis
        real(dp) :: centro(3), ponto(3), normal(3), t_ray, l_lua(3)
        real(dp) :: detalhe
        sep = acos(max(-1.0_dp, min(1.0_dp, &
              dot_product(d, lua_dir_local(:, j)))))
        raio_vis = lua_raio_ang(j) * merge(1.0_dp, &
                   astro_escala_disco_lua, astro_fisico)
        if (sep < raio_vis + aa) then
          cob = 1.0_dp - suavizar3(raio_vis - aa, raio_vis + aa, sep)
          dist = lua_dist_km(j)
          raio_km_vis = sin(raio_vis) * dist
          centro = dist * lua_dir_local(:, j)
          t_ray = dist * cos(sep) - sqrt(max(0.0_dp, &
                  raio_km_vis**2 - (dist * sin(sep))**2))
          ponto = t_ray * d
          normal = (ponto - centro) / max(raio_km_vis, 1.0e-9_dp)
          detalhe = 0.62_dp + 0.68_dp * fbm3_n( &
            normal(1) * 3.0_dp, normal(2) * 3.0_dp, &
            normal(3) * 3.0_dp, astro_semente, 89_c_int64_t, 4)
          l_lua = 0.0_dp
          do i = 1, astro_n_sois
            l_lua = l_lua + astro_luas(9, j) / PI * sol_irrad(i) * &
              sol_cor(:, i) * max(0.0_dp, &
              dot_product(normal, sol_dir_local(:, i)))
          end do
          l_lua = l_lua * detalhe * (1.0_dp - 0.92_dp * lua_sombra(j))
          l_lua = l_lua + 0.030_dp * astro_luas(9, j)
          l_corpos = (1.0_dp - cob) * l_corpos + cob * l_lua
          cobertura_lua = max(cobertura_lua, cob)
        end if
      end block
    end do
  end subroutine radiancia_astros

  ! Sois que iluminam o ceu: com astronomia definida, todos os
  ! sois configurados com direcao, irradiancia ja descontado o
  ! eclipse e cor de Planck. Sem astronomia, o sol unico do
  ! pedido com E_SOL branco, o caminho de antes sem custo novo.
  subroutine sois_efetivos(s, dirs, irrads, cores, n_sois)
    real(dp), intent(in) :: s(3)
    real(dp), intent(out) :: dirs(3, ASTRO_MAX_SOIS)
    real(dp), intent(out) :: irrads(ASTRO_MAX_SOIS)
    real(dp), intent(out) :: cores(3, ASTRO_MAX_SOIS)
    integer, intent(out) :: n_sois
    if (astro_ativo .and. astro_n_sois >= 1) then
      n_sois = astro_n_sois
      dirs = sol_dir_local
      irrads = sol_irrad
      cores = sol_cor
    else
      n_sois = 1
      dirs = 0.0_dp; irrads = 0.0_dp; cores = 1.0_dp
      dirs(:, 1) = s
      irrads(1) = E_SOL
    end if
  end subroutine sois_efetivos

  ! Fontes da soma J da composicao: sois e luas, luar tambem
  ! ilumina ar e nuvem. Irradiancia do luar e exagero artistico
  ! declarado, ganho do editor vezes fase, albedo e sombra do
  ! planeta, cor azulada forte para a Haruna. Vk do observador
  ! vale para sol; lua usa 1, declarado.
  subroutine fontes_efetivas(s, dirs, irrads, cores, vis_feixe, n_fontes)
    real(dp), intent(in) :: s(3)
    real(dp), intent(out) :: dirs(3, 8), irrads(8), cores(3, 8)
    real(dp), intent(out) :: vis_feixe(8)
    integer, intent(out) :: n_fontes
    integer :: k
    dirs = 0.0_dp; irrads = 0.0_dp; cores = 1.0_dp; vis_feixe = 1.0_dp
    call sois_efetivos(s, dirs(:, 1:ASTRO_MAX_SOIS), &
                       irrads(1:ASTRO_MAX_SOIS), &
                       cores(:, 1:ASTRO_MAX_SOIS), n_fontes)
    do k = 1, n_fontes
      vis_feixe(k) = vis_feixe_sol(k)
    end do
    if (.not. astro_ativo) return
    do k = 1, astro_n_luas
      if (n_fontes >= 8) exit
      if (lua_fase(k) <= 0.0_dp .or. astro_ganho_luar <= 0.0_dp) cycle
      n_fontes = n_fontes + 1
      dirs(:, n_fontes) = lua_dir_local(:, k)
      irrads(n_fontes) = E_SOL * 0.015_dp * astro_ganho_luar * &
        lua_fase(k) * (astro_luas(9, k) / 0.14_dp) * &
        (1.0_dp - lua_sombra(k))
      cores(:, n_fontes) = [0.72_dp, 0.85_dp, 1.20_dp]
      vis_feixe(n_fontes) = 1.0_dp
    end do
  end subroutine fontes_efetivas

  ! Radiancia do ceu com nuvem do genero pedido, 0 sem nuvem, na
  ! direcao d com sol s, vetores unitarios com y para cima. Com
  ! astronomia definida, s e o sol principal e a soma por sol da
  ! receita entra na atmosfera e na nuvem. As transmitancias
  ! opcionais sao a da atmosfera na direcao e a da nuvem, para a
  ! composicao dos astros atras das duas.
  subroutine radiancia_ceu(d, s, genero, semente, tempo, passos_ceu, &
                           passos_nuvem, rad, rad_zenite_in, &
                           pixel_x, pixel_y, trans_atm_out, &
                           trans_nuvem_out)
    real(dp), intent(in) :: d(3), s(3), tempo
    integer, intent(in) :: genero, passos_ceu, passos_nuvem
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: rad(3)
    real(dp), intent(in), optional :: rad_zenite_in(3)
    integer, intent(in), optional :: pixel_x, pixel_y
    real(dp), intent(out), optional :: trans_atm_out(3)
    real(dp), intent(out), optional :: trans_nuvem_out
    real(dp) :: origem(3), b, disc, t_max, ds, t, ponto(3), h, mu
    real(dp) :: rho_r, rho_m, rho_o, tau_vista(3), trans_vista(3), trans_sol(3)
    real(dp) :: pr, pm, vis, rad_ceu(3), rad_zenite(3), zenite(3)
    real(dp) :: azul, rad_amostra(3), trans_nuvem, tn_amostra
    real(dp) :: dirs(3, 8), irrads(8), cores(3, 8), vis_fonte(8)
    real(dp) :: mu_sol
    integer :: i, c, n_amostras, quadro, n_sois, k
    origem = [0.0_dp, R_TERRA + OBS_ALT, 0.0_dp]
    call fontes_efetivas(s, dirs, irrads, cores, vis_fonte, n_sois)
    mu = -1.0_dp
    do k = 1, n_sois
      mu = max(mu, max(-1.0_dp, min(1.0_dp, dot_product(d, dirs(:, k)))))
    end do
    b = dot_product(origem, d)
    disc = b * b - (dot_product(origem, origem) - R_ATM * R_ATM)
    t_max = -b + sqrt(max(0.0_dp, disc))
    disc = b * b - (dot_product(origem, origem) - R_TERRA * R_TERRA)
    if (disc > 0.0_dp .and. -b - sqrt(disc) > 0.0_dp) &
      t_max = min(t_max, -b - sqrt(disc))
    ds = t_max / real(max(1, passos_ceu), dp)
    tau_vista = 0.0_dp; rad_ceu = 0.0_dp
    do i = 1, max(1, passos_ceu)
      t = (real(i, dp) - 0.5_dp) * ds
      ponto = origem + t * d
      h = sqrt(dot_product(ponto, ponto)) - R_TERRA
      call densidades_atm(h, rho_r, rho_m, rho_o)
      do c = 1, 3
        trans_vista(c) = exp(-(tau_vista(c) + 0.5_dp * ds * &
          (BETA_R(c) * rho_r + BETA_M_EXT * rho_m + BETA_O(c) * rho_o)))
        tau_vista(c) = tau_vista(c) + ds * &
          (BETA_R(c) * rho_r + BETA_M_EXT * rho_m + BETA_O(c) * rho_o)
      end do
      ! Soma por sol da receita: direcao, cor e intensidade
      ! E proporcional a L/r^2 de cada sol, com a sombra da
      ! Terra e a transmitancia ate cada um.
      do k = 1, n_sois
        if (irrads(k) <= 0.0_dp) cycle
        vis = sombra_terra(ponto, dirs(:, k)) * vis_fonte(k)
        if (vis <= 0.0_dp) cycle
        call transmitancia_lut(h, dot_product(ponto, dirs(:, k)) / &
                               sqrt(dot_product(ponto, ponto)), trans_sol)
        mu_sol = max(-1.0_dp, min(1.0_dp, dot_product(d, dirs(:, k))))
        pr = fase_rayleigh(mu_sol); pm = fase_mie(mu_sol, G_MIE)
        do c = 1, 3
          rad_ceu(c) = rad_ceu(c) + irrads(k) * cores(c, k) * &
            trans_vista(c) * trans_sol(c) * vis * &
            (BETA_R(c) * rho_r * pr + BETA_M_ESP * rho_m * pm) * ds
        end do
      end do
    end do
    rad = rad_ceu
    if (present(trans_atm_out)) trans_atm_out = exp(-tau_vista)
    if (present(trans_nuvem_out)) trans_nuvem_out = 1.0_dp
    if (genero < 1 .or. genero > N_GENEROS + 1) return
    if (present(rad_zenite_in)) then
      rad_zenite = rad_zenite_in
    else
      zenite = [0.0_dp, 1.0_dp, 0.0_dp]
      call radiancia_ceu_sem_nuvem(zenite, s, passos_ceu, rad_zenite)
    end if
    ! Azul do pixel para o jitter. Chamada direta sem pixel,
    ! como na validacao, deriva um pixel deterministico da
    ! direcao, so para o jitter nao voltar a ser rand.
    if (present(pixel_x) .and. present(pixel_y)) then
      azul = ruido_azul_pixel(pixel_x, pixel_y)
    else
      azul = ruido_azul_pixel(int((d(1) + 1.0_dp) * 512.0_dp), &
                              int((d(2) + 1.0_dp) * 256.0_dp))
    end if
    ! Acumulacao deterministica perto do Sol: o panorama e
    ! estatico e fica em cache, entao em vez de quadro seguinte
    ! com reprojecao, N amostras com a sequencia de jitter dos
    ! especialistas entram na mesma media corrida
    ! L = L_ant + (L_novo - L_ant)/N, teto N igual a 12.
    ! Longe do Sol N igual a 1 e o custo e o de antes.
    n_amostras = amostras_acumulacao(mu)
    trans_nuvem = 1.0_dp
    do quadro = 0, n_amostras - 1
      rad_amostra = rad_ceu
      tn_amostra = 1.0_dp
      if (genero == 11) then
        ! Ceu pelo tempo: candidatos de cima para baixo, cada um
        ! compondo sobre o fundo ja integrado.
        block
          integer, parameter :: ORDEM(10) = [1, 2, 3, 4, 5, 6, 10, 7, 8, 9]
          ! Passos por genero no modo tempo: camada opaca fecha
          ! cedo pelo tn, camada fina precisa de menos amostra.
          integer, parameter :: PASSOS_TEMPO(10) = &
            [12, 16, 12, 16, 8, 8, 12, 8, 24, 24]
          integer :: gi
          real(dp) :: fundo(3), tn_genero
          do gi = 1, 10
            if (cob_estado(ORDEM(gi)) <= 0.005_dp) cycle
            fundo = rad_amostra
            call integrar_nuvem(origem, d, s, ORDEM(gi), semente, tempo, &
                                max(4, PASSOS_TEMPO(ORDEM(gi)) * &
                                passos_nuvem / 16), mu, fundo, &
                                rad_zenite, rad_amostra, azul, quadro, &
                                tn_genero)
            tn_amostra = tn_amostra * tn_genero
          end do
        end block
      else
        call integrar_nuvem(origem, d, s, genero, semente, tempo, &
                            passos_nuvem, mu, rad_ceu, rad_zenite, &
                            rad_amostra, azul, quadro, tn_amostra)
      end if
      if (quadro == 0) then
        rad = rad_amostra
        trans_nuvem = tn_amostra
      else
        do c = 1, 3
          rad(c) = acumular_temporal(rad(c), rad_amostra(c), quadro + 1)
        end do
        trans_nuvem = acumular_temporal(trans_nuvem, tn_amostra, &
                                        quadro + 1)
      end if
    end do
    if (present(trans_nuvem_out)) trans_nuvem_out = trans_nuvem
  end subroutine radiancia_ceu

  subroutine radiancia_ceu_sem_nuvem(d, s, passos_ceu, rad)
    real(dp), intent(in) :: d(3), s(3)
    integer, intent(in) :: passos_ceu
    real(dp), intent(out) :: rad(3)
    call radiancia_ceu(d, s, 0, 0_c_int64_t, 0.0_dp, passos_ceu, 1, rad)
  end subroutine radiancia_ceu_sem_nuvem

  subroutine integrar_nuvem(origem, d, s, genero, semente, tempo, passos, &
                            mu, rad_ceu, rad_zenite, rad, azul, quadro, &
                            trans_nuvem_out)
    real(dp), intent(in) :: origem(3), d(3), s(3), tempo, mu, azul
    real(dp), intent(in) :: rad_ceu(3), rad_zenite(3)
    integer, intent(in) :: genero, passos, quadro
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: rad(3)
    real(dp), intent(out), optional :: trans_nuvem_out
    real(dp) :: zb, zt, sigma, cobertura, escala(3), seg(2, 2)
    real(dp) :: ln(3), tn, t0, t1, ds, t, ponto(3), h, u, rho, sigma_ext, a
    real(dp) :: trans_sol(3), trans_vista(3), tau_obs(3), tau_ponto(3)
    real(dp) :: luz(3), amb(3), vis, tau_s
    real(dp) :: pn_ordem(0:2, 8), mu_sol(8)
    real(dp) :: dirs(3, 8), irrads(8), cores(3, 8), vis_fonte(8)
    real(dp) :: e_tau, e_tau_meio, fator_luz, raio_ponto
    integer :: ruido, perfil, nseg, k, i, ordem, passos_eff, n_sois, ks
    real(dp) :: jitter, amplitude
    call genero_info(genero, zb, zt, sigma, cobertura, escala, ruido, perfil)
    call segmentos_camada(origem, d, zb, zt, seg, nseg)
    ln = 0.0_dp; tn = 1.0_dp
    call fontes_efetivas(s, dirs, irrads, cores, vis_fonte, n_sois)
    ! Fase por ordem e por sol e tau do observador sao constantes
    ! do raio: fora do laco de passos, desempenho preservado.
    do ks = 1, n_sois
      mu_sol(ks) = max(-1.0_dp, min(1.0_dp, dot_product(d, dirs(:, ks))))
      do ordem = 0, 2
        pn_ordem(ordem, ks) = fase_nuvem_ordem(mu_sol(ks), ordem)
      end do
    end do
    call tau_lut(OBS_ALT, d(2), tau_obs)
    ! Jitter azul dos especialistas no lugar do rand por
    ! direcao: jitter = frac(azul(pixel) + 0,618034 quadro),
    ! com o azul girado pelo genero para camadas nao errarem
    ! juntas.
    jitter = jitter_quadro(azul + 0.618034_dp * real(genero, dp), quadro)
    ! Amplitude em rampa: dentro da regiao acumulada o jitter
    ! cobre o passo inteiro e a media resolve o dither azul.
    ! Fora dela, amostra unica com jitter de passo inteiro
    ! ditheriza o panorama estatico em xadrez, medido na
    ! amostra, entao a amplitude cai para 0,15 do passo, com
    ! rampa entre mu 0,8 e 0,9
    ! para nao desenhar fronteira. A formula do jitter nao
    ! muda, muda so quanto do passo ele desloca.
    amplitude = 0.15_dp + 0.85_dp * suavizar3(0.80_dp, 0.90_dp, mu)
    ! Passos em direcao ao Sol adaptativos: aproximando do Sol
    ! sem acumular ainda, um quarto a mais de passos. Dentro
    ! da acumulacao cada amostra usa tres quartos dos passos,
    ! porque N amostras ja multiplicam a avaliacao e o total
    ! efetivo continua bem acima do passo unico de antes.
    passos_eff = max(1, passos)
    if (mu >= 0.90_dp) then
      passos_eff = max(8, passos_eff * 3 / 4)
    else if (mu >= 0.80_dp) then
      passos_eff = passos_eff + passos_eff / 4
    end if
    do k = 1, nseg
      t0 = seg(1, k); t1 = seg(2, k)
      ds = (t1 - t0) / real(passos_eff, dp)
      do i = 1, passos_eff
        if (tn < 0.001_dp) exit
        t = t0 + (real(i, dp) - 0.5_dp + amplitude * (jitter - 0.5_dp)) * ds
        ponto = origem + t * d
        raio_ponto = sqrt(dot_product(ponto, ponto))
        h = raio_ponto - R_TERRA
        call densidade_nuvem(genero, ponto(1), h, ponto(3), semente, &
                             tempo, rho, sigma_ext)
        if (sigma_ext <= 0.0_dp) cycle
        u = (h - zb) / (zt - zb)
        ! Luz da nuvem somada por sol, cada um com sombra da
        ! Terra, transmitancia e tau ate ele. Um sol so e o
        ! caminho de antes.
        luz = 0.0_dp
        do ks = 1, n_sois
          if (irrads(ks) <= 0.0_dp) cycle
          vis = sombra_terra(ponto, dirs(:, ks)) * vis_fonte(ks)
          if (vis <= 0.0_dp) cycle
          call transmitancia_lut(h, dot_product(ponto, dirs(:, ks)) / &
                                 raio_ponto, trans_sol)
          tau_s = tau_nuvem_sol(ponto, dirs(:, ks), genero, semente, &
                                tempo, sigma_ext, mu_sol(ks))
          ! exp(-tau/2) e exp(-tau/4) por raiz do exp(-tau).
          e_tau = exp(-tau_s)
          e_tau_meio = sqrt(e_tau)
          fator_luz = irrads(ks) * vis * (pn_ordem(0, ks) * e_tau + &
            0.5_dp * pn_ordem(1, ks) * e_tau_meio + &
            0.25_dp * pn_ordem(2, ks) * sqrt(e_tau_meio))
          luz = luz + trans_sol * cores(:, ks) * fator_luz
        end do
        amb = rad_zenite * (0.5_dp + 0.5_dp * u)
        ! Tatm(O,P): profundidade optica do observador ate o topo na
        ! direcao da vista menos a do ponto ate o topo na mesma
        ! direcao, as duas pela tabela. E a integral no trecho O a P.
        call tau_lut(h, dot_product(ponto, d) / raio_ponto, tau_ponto)
        trans_vista = exp(-max(0.0_dp, tau_obs - tau_ponto))
        a = exp(-sigma_ext * ds)
        ln = ln + tn * trans_vista * (luz + amb) * (1.0_dp - a)
        tn = tn * a
      end do
    end do
    rad = ln + tn * rad_ceu
    if (any(rad /= rad)) rad = rad_ceu
    if (present(trans_nuvem_out)) trans_nuvem_out = tn
  end subroutine integrar_nuvem

  ! Integral de sigma_ext do ponto ate sair da camada na direcao do
  ! Sol, quadratura de Simpson por segmento reaproveitando a
  ! densidade ja calculada no ponto: duas avaliacoes novas por
  ! segmento em vez de marchar a camada inteira de novo.
  function tau_nuvem_sol(ponto, s, genero, semente, tempo, sigma_ponto, &
      mu) result(tau_s)
    real(dp), intent(in) :: ponto(3), s(3), tempo, sigma_ponto, mu
    integer, intent(in) :: genero
    integer(c_int64_t), intent(in) :: semente
    real(dp) :: tau_s, zb, zt, sigma, cobertura, escala(3), seg(2, 2)
    real(dp) :: p(3), h, rho, sigma_meio, sigma_fim, comprimento, sigma_ini
    real(dp) :: a_seg, b_seg
    integer :: ruido, perfil, nseg, k, nsub, j
    call genero_info(genero, zb, zt, sigma, cobertura, escala, ruido, perfil)
    call segmentos_camada(ponto, s, zb, zt, seg, nseg)
    ! Passos ate o Sol adaptativos: um Simpson so por segmento
    ! superestima o tau_s e escurece a nuvem, medido como
    ! circulo de fronteira quando a subdivisao so valia perto
    ! do Sol. Entao dois subsegmentos de Simpson em todo o
    ! ceu, reaproveitando a ponta anterior, e tres bem perto
    ! do Sol, onde a fase para frente amplifica o erro.
    nsub = 2
    if (mu >= 0.97_dp) nsub = 3
    if (mu < 0.97_dp .and. sigma_ponto * &
        sum(seg(2, :) - seg(1, :)) < 0.3_dp) nsub = 1
    tau_s = 0.0_dp
    do k = 1, nseg
      comprimento = (seg(2, k) - seg(1, k)) / real(nsub, dp)
      if (comprimento <= 0.0_dp) cycle
      sigma_ini = sigma_ponto
      if (.not. (k == 1 .and. seg(1, k) <= 0.0_dp)) then
        p = ponto + seg(1, k) * s
        h = sqrt(dot_product(p, p)) - R_TERRA
        call densidade_nuvem(genero, p(1), h, p(3), semente, tempo, &
                             rho, sigma_ini)
      end if
      do j = 1, nsub
        a_seg = seg(1, k) + real(j - 1, dp) * comprimento
        b_seg = a_seg + comprimento
        p = ponto + 0.5_dp * (a_seg + b_seg) * s
        h = sqrt(dot_product(p, p)) - R_TERRA
        call densidade_nuvem(genero, p(1), h, p(3), semente, tempo, &
                             rho, sigma_meio)
        p = ponto + b_seg * s
        h = sqrt(dot_product(p, p)) - R_TERRA
        call densidade_nuvem(genero, p(1), h, p(3), semente, tempo, &
                             rho, sigma_fim)
        tau_s = tau_s + comprimento * &
          (sigma_ini + 4.0_dp * sigma_meio + sigma_fim) / 6.0_dp
        sigma_ini = sigma_fim
      end do
    end do
  end function tau_nuvem_sol

  ! Compatibilidade: radiancia sem nuvem a partir dos cossenos.
  subroutine ceu_radiancia(cos_vista, cos_sol, mu, rad)
    real(dp), intent(in) :: cos_vista, cos_sol, mu
    real(dp), intent(out) :: rad(3)
    real(dp) :: d(3), s(3), dv, ds_h
    dv = sqrt(max(0.0_dp, 1.0_dp - cos_vista * cos_vista))
    d = [dv, cos_vista, 0.0_dp]
    if (dv > 1.0e-12_dp) then
      ds_h = (mu - cos_vista * cos_sol) / dv
    else
      ds_h = sqrt(max(0.0_dp, 1.0_dp - cos_sol * cos_sol))
    end if
    ds_h = max(-1.0_dp, min(1.0_dp, ds_h))
    s = [ds_h, cos_sol, sqrt(max(0.0_dp, 1.0_dp - cos_sol * cos_sol - ds_h * ds_h))]
    call radiancia_ceu_sem_nuvem(d, s, 32, rad)
  end subroutine ceu_radiancia


  ! Relacao de dispersao de ondas de gravidade em profundidade h.
  pure function dispersao_omega(k, profundidade) result(omega)
    real(dp), intent(in) :: k, profundidade
    real(dp) :: omega
    omega = sqrt(GRAVIDADE * k * tanh(k * profundidade))
  end function dispersao_omega

  ! Hibrido dos especialistas anonimos: lago com Gerstner dimensionado
  ! pelo vento U e pela pista F, rio na grade de aguas rasas, queda
  ! em particulas trocando massa com a grade. Gerstner e normais sao
  ! so desenho e nao empurram a agua: simplificacao declarada, onda
  ! interagindo com margem ou objeto pediria modelo dispersivo tipo
  ! Boussinesq.
  pure function onda_vento_hs(vento, pista) result(hs)
    real(dp), intent(in) :: vento, pista
    real(dp) :: hs
    hs = 0.0016_dp * max(vento, 0.0_dp) * sqrt(max(pista, 0.0_dp) / GRAVIDADE)
  end function onda_vento_hs

  pure function onda_vento_tp(vento, pista) result(tp)
    real(dp), intent(in) :: vento, pista
    real(dp) :: tp, u
    u = max(vento, 1.0e-6_dp)
    tp = 0.286_dp * (u / GRAVIDADE) * (GRAVIDADE * max(pista, 0.0_dp) / (u * u))**(1.0_dp / 3.0_dp)
  end function onda_vento_tp

  ! Particulas que a vazao q = h u na borda gera num passo, massa
  ! mp cada: Np = rho q dz dt / mp, fracao acumulada por quem chama.
  pure function particulas_da_vazao(q, dz, dt, mp) result(np)
    real(dp), intent(in) :: q, dz, dt, mp
    real(dp) :: np
    np = 1000.0_dp * q * dz * dt / max(mp, 1.0e-12_dp)
  end function particulas_da_vazao

  pure function f0_agua() result(f0)
    real(dp) :: f0
    f0 = ((N_AGUA - 1.0_dp) / (N_AGUA + 1.0_dp))**2
  end function f0_agua

  ! Aproximacao de Schlick para o Fresnel dieletrico.
  pure function fresnel_schlick(cos_theta, f0) result(f)
    real(dp), intent(in) :: cos_theta, f0
    real(dp) :: f, m
    m = 1.0_dp - max(0.0_dp, min(1.0_dp, cos_theta))
    f = f0 + (1.0_dp - f0) * m**5
  end function fresnel_schlick

  ! BRDF difusa de Lambert. Integral no hemisferio com peso cosseno
  ! igual ao albedo, portanto menor ou igual a 1 para albedo valido.
  pure function brdf_lambert(albedo) result(f)
    real(dp), intent(in) :: albedo
    real(dp) :: f
    f = albedo / PI
  end function brdf_lambert

  ! Distribuicao GGX normalizada para o especular da agua.
  pure function ggx_d(ndoth, alfa) result(d)
    real(dp), intent(in) :: ndoth, alfa
    real(dp) :: d, a2, denom
    a2 = alfa * alfa
    denom = ndoth * ndoth * (a2 - 1.0_dp) + 1.0_dp
    d = a2 / (PI * denom * denom)
  end function ggx_d

  ! Campo de altura da agua em metros e gradiente em m/m, soma de ondas
  ! direcionais com vetores de onda inteiros no dominio, logo tileavel,
  ! cada uma com omega da relacao de dispersao. Amplitudes e direcoes
  ! vem da semente. Espectro e amplitudes: escolha artistica declarada,
  ! a relacao entre k, omega e fase e a fisica.

  ! Componentes de onda precomputados uma vez por geracao: sem isto o
  ! hash, a dispersao e os vetores de onda eram recalculados por pixel.
  pure subroutine preparar_ondas(semente, comp_m, comp_n, comp_amp, comp_fase, &
                                 comp_omega, comp_kx, comp_ky)
    integer(c_int64_t), intent(in) :: semente
    integer, intent(out) :: comp_m(N_ONDAS), comp_n(N_ONDAS)
    real(dp), intent(out) :: comp_amp(N_ONDAS), comp_fase(N_ONDAS)
    real(dp), intent(out) :: comp_omega(N_ONDAS), comp_kx(N_ONDAS), comp_ky(N_ONDAS)
    integer :: i
    real(dp) :: ang, kmag_ciclos, k
    do i = 1, N_ONDAS
      ang = 2.0_dp * PI * hash2(int(i, c_int64_t), 1_c_int64_t, semente, 61_c_int64_t)
      kmag_ciclos = 3.0_dp + 29.0_dp * &
        hash2(int(i, c_int64_t), 2_c_int64_t, semente, 61_c_int64_t)**2
      comp_m(i) = nint(kmag_ciclos * cos(ang))
      comp_n(i) = nint(kmag_ciclos * sin(ang))
      if (comp_m(i) == 0 .and. comp_n(i) == 0) comp_m(i) = 1
      k = 2.0_dp * PI * sqrt(real(comp_m(i)**2 + comp_n(i)**2, dp)) / AGUA_LADO_M
      comp_omega(i) = dispersao_omega(k, AGUA_PROF_M)
      comp_amp(i) = 0.16_dp / (1.0_dp + 0.35_dp * real(i, dp))
      comp_fase(i) = 2.0_dp * PI * hash2(int(i, c_int64_t), 3_c_int64_t, semente, 61_c_int64_t)
      comp_kx(i) = 2.0_dp * PI * real(comp_m(i), dp) / AGUA_LADO_M
      comp_ky(i) = 2.0_dp * PI * real(comp_n(i), dp) / AGUA_LADO_M
    end do
  end subroutine preparar_ondas

  pure subroutine agua_campo_comp(u, v, tempo, comp_m, comp_n, comp_amp, &
                                  comp_fase, comp_omega, comp_kx, comp_ky, &
                                  altura_m, dhdx, dhdy)
    real(dp), intent(in) :: u, v, tempo
    integer, intent(in) :: comp_m(N_ONDAS), comp_n(N_ONDAS)
    real(dp), intent(in) :: comp_amp(N_ONDAS), comp_fase(N_ONDAS)
    real(dp), intent(in) :: comp_omega(N_ONDAS), comp_kx(N_ONDAS), comp_ky(N_ONDAS)
    real(dp), intent(out) :: altura_m, dhdx, dhdy
    integer :: i
    real(dp) :: arg, s, c
    altura_m = 0.0_dp; dhdx = 0.0_dp; dhdy = 0.0_dp
    do i = 1, N_ONDAS
      arg = 2.0_dp * PI * (real(comp_m(i), dp) * u + real(comp_n(i), dp) * v) &
            - comp_omega(i) * tempo + comp_fase(i)
      s = sin(arg); c = cos(arg)
      altura_m = altura_m + comp_amp(i) * s
      dhdx = dhdx + comp_amp(i) * comp_kx(i) * c
      dhdy = dhdy + comp_amp(i) * comp_ky(i) * c
    end do
  end subroutine agua_campo_comp

  pure subroutine agua_campo(u, v, tempo, semente, altura_m, dhdx, dhdy)
    real(dp), intent(in) :: u, v, tempo
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: altura_m, dhdx, dhdy
    integer :: comp_m(N_ONDAS), comp_n(N_ONDAS)
    real(dp) :: comp_amp(N_ONDAS), comp_fase(N_ONDAS)
    real(dp) :: comp_omega(N_ONDAS), comp_kx(N_ONDAS), comp_ky(N_ONDAS)
    call preparar_ondas(semente, comp_m, comp_n, comp_amp, comp_fase, &
                        comp_omega, comp_kx, comp_ky)
    call agua_campo_comp(u, v, tempo, comp_m, comp_n, comp_amp, comp_fase, &
                         comp_omega, comp_kx, comp_ky, altura_m, dhdx, dhdy)
  end subroutine agua_campo

  pure function tom(v) result(r)
    real(dp), intent(in) :: v
    real(dp) :: r
    r = tom_exposicao(v, 1.0_dp)
  end function tom

  ! Mapeamento unico no final da composicao dos amigos:
  ! pixel = 255 (1 - exp(-k L))^(1/2,2), aqui em 0 a 1.
  pure function tom_exposicao(v, k) result(r)
    real(dp), intent(in) :: v, k
    real(dp) :: r
    r = limitar((1.0_dp - exp(-max(0.0_dp, k) * &
                 max(0.0_dp, v)))**(1.0_dp / 2.2_dp))
  end function tom_exposicao

  ! k automatico: 0,18 sobre a media geometrica da luminancia,
  ! preso entre kmin e kmax para a noite nao virar dia.
  pure function exposicao_alvo(media_ln_y) result(k)
    real(dp), intent(in) :: media_ln_y
    real(dp) :: k
    k = max(0.20_dp, min(3.0_dp, 0.18_dp / exp(media_ln_y)))
  end function exposicao_alvo

  function k_exposicao_atual() result(k)
    real(dp) :: k
    if (exposicao_fixa .or. k_exposicao <= 0.0_dp) then
      k = 1.0_dp
    else
      k = k_exposicao
    end if
    k = k * exposicao_manual
  end function k_exposicao_atual

  subroutine gerar(tipo, semente, largura, altura_px, tempo, sol_elev, sol_azim, genero, saida, status)
    integer(c_int), intent(in) :: tipo, largura, altura_px, genero
    integer(c_int64_t), intent(in) :: semente
    real(c_float), intent(in) :: tempo, sol_elev, sol_azim
    type(c_ptr), intent(in) :: saida
    integer(c_int), intent(out) :: status
    integer(1), pointer :: px(:)
    integer :: x, y, i
    real(dp) :: u, v, r, g, b, lx, ly, lz, t_s, elev_s, azim_s
    integer :: comp_m(N_ONDAS), comp_n(N_ONDAS)
    real(dp) :: comp_amp(N_ONDAS), comp_fase(N_ONDAS)
    real(dp) :: comp_omega(N_ONDAS), comp_kx(N_ONDAS), comp_ky(N_ONDAS)
    real(dp) :: ceu_ref(3), sol(3), zenite(3), rad_zenite(3)

    status = 0_c_int
    if (.not. dimensao_ok(largura, altura_px)) then
      status = 1_c_int; return
    end if
    if (tipo < 1_c_int .or. tipo > 4_c_int) then
      status = 2_c_int; return
    end if
    if (genero < 0_c_int .or. genero > int(N_GENEROS + 1, c_int)) then
      status = 3_c_int; return
    end if
    call c_f_pointer(saida, px, [int(largura, c_int64_t) * int(altura_px, c_int64_t) * 4_c_int64_t])
    t_s = real(tempo, dp); elev_s = real(sol_elev, dp); azim_s = real(sol_azim, dp)
    lx = cos(elev_s) * cos(azim_s)
    ly = cos(elev_s) * sin(azim_s)
    lz = sin(elev_s)
    pixel_rad = 2.0_dp * PI / real(max(1, largura), dp)
    tempo_render = (genero == int(N_GENEROS + 1, c_int))
    block
      character(8) :: fisico
      integer :: tam
      call get_environment_variable("ISHTAR_CEU_FISICO", fisico, tam)
      astro_fisico = (tam == 1 .and. fisico(1:1) == "1")
      call get_environment_variable("ISHTAR_EXPOSICAO_FIXA", fisico, tam)
      exposicao_fixa = (tam == 1 .and. fisico(1:1) == "1")
    end block
    call preparar_transmitancia()
    sol = [lx, lz, ly]
    if (astro_ativo) then
      ! Com astronomia, a efemeride manda: o sol principal vem
      ! dela e elevacao e azimute do pedido nao posicionam mais
      ! o ceu. O panorama do fundo prepara uma vez, em cache,
      ! antes do laco paralelo de pixels.
      sol = sol_dir_local(:, 1)
      elev_s = asin(max(-1.0_dp, min(1.0_dp, sol(2))))
      azim_s = atan2(sol(3), sol(1))
      if (tipo == TIPO_CEU) call preparar_panorama_astros(semente, int(largura))
    end if
    zenite = [0.0_dp, 1.0_dp, 0.0_dp]
    call radiancia_ceu(zenite, sol, 0, semente, t_s, 32, 1, rad_zenite)
    ceu_ref = [tom(rad_zenite(1)), tom(rad_zenite(2)), tom(rad_zenite(3))]
    call preparar_ondas(semente, comp_m, comp_n, comp_amp, comp_fase, &
                        comp_omega, comp_kx, comp_ky)
    if (tipo == TIPO_CEU) then
      ! Composicao dos amigos: radiancia linear de todos os
      ! pixels primeiro, exposicao automatica pela media de
      ! ln(Y + 1e-6) com k preso e suavizado no tempo, mapeamento
      ! de cor uma unica vez no final, apresentacao forte depois
      ! da fisica. Exposicao fixa da k igual a 1 exato.
      block
        real(real32), allocatable :: buf(:, :, :)
        real(dp) :: rad(3), soma_ln, media_ln, k_alvo, k_uso, lum
        integer(c_int64_t) :: conta
        allocate(buf(3, largura, altura_px))
        !$omp parallel do schedule(static) collapse(2) &
        !$omp& private(x, y, rad) &
        !$omp& if(int(largura, c_int64_t) * int(altura_px, c_int64_t) > 16384_c_int64_t)
        do y = 0, altura_px - 1
          do x = 0, largura - 1
            call pixel_ceu_rad(x, y, largura, altura_px, t_s, elev_s, &
                               azim_s, int(genero), semente, &
                               rad_zenite, rad)
            buf(:, x + 1, y + 1) = real(rad, real32)
          end do
        end do
        !$omp end parallel do
        soma_ln = 0.0_dp; conta = 0_c_int64_t
        do y = 1, altura_px
          do x = 1, largura
            if (buf(1, x, y) < 0.0_real32) cycle
            lum = 0.2126_dp * real(buf(1, x, y), dp) + &
                  0.7152_dp * real(buf(2, x, y), dp) + &
                  0.0722_dp * real(buf(3, x, y), dp)
            soma_ln = soma_ln + log(max(0.0_dp, lum) + 1.0e-6_dp)
            conta = conta + 1_c_int64_t
          end do
        end do
        if (exposicao_fixa .or. conta == 0_c_int64_t) then
          k_uso = 1.0_dp
        else
          media_ln = soma_ln / real(conta, dp)
          k_alvo = exposicao_alvo(media_ln)
          if (k_exposicao <= 0.0_dp) then
            k_exposicao = k_alvo
          else
            ! Suaviza no tempo para a imagem nao piscar entre
            ! geracoes do tempo acelerado.
            k_exposicao = exp(0.65_dp * log(k_exposicao) + &
                              0.35_dp * log(k_alvo))
          end if
          k_uso = k_exposicao
        end if
        k_uso = k_uso * exposicao_manual
        !$omp parallel do schedule(static) collapse(2) &
        !$omp& private(x, y, r, g, b, i) &
        !$omp& if(int(largura, c_int64_t) * int(altura_px, c_int64_t) > 16384_c_int64_t)
        do y = 0, altura_px - 1
          do x = 0, largura - 1
            if (buf(1, x + 1, y + 1) < 0.0_real32) then
              r = 0.0_dp; g = 0.0_dp; b = 0.0_dp
            else
              r = tom_exposicao(real(buf(1, x + 1, y + 1), dp), k_uso)
              g = tom_exposicao(real(buf(2, x + 1, y + 1), dp), k_uso)
              b = tom_exposicao(real(buf(3, x + 1, y + 1), dp), k_uso)
              if (.not. astro_fisico) &
                call apresentacao_ceu(r, g, b, elev_s)
            end if
            i = (y * largura + x) * 4
            px(i + 1) = byte_rgba(r)
            px(i + 2) = byte_rgba(g)
            px(i + 3) = byte_rgba(b)
            px(i + 4) = int(-1, 1)
          end do
        end do
        !$omp end parallel do
        deallocate(buf)
      end block
      return
    end if
    !$omp parallel do schedule(static) collapse(2) &
    !$omp& private(x, y, u, v, r, g, b, i) &
    !$omp& if(int(largura, c_int64_t) * int(altura_px, c_int64_t) > 16384_c_int64_t)
    do y = 0, altura_px - 1
      do x = 0, largura - 1
        v = real(y, dp) / real(altura_px, dp)
        u = real(x, dp) / real(largura, dp)
        select case (tipo)
        case (TIPO_CEU)
          call pixel_ceu(x, y, largura, altura_px, t_s, elev_s, azim_s, int(genero), semente, rad_zenite, r, g, b)
        case (TIPO_AGUA)
          call pixel_agua(u, v, t_s, lx, ly, lz, semente, comp_m, comp_n, &
                          comp_amp, comp_fase, comp_omega, comp_kx, comp_ky, &
                          ceu_ref, r, g, b)
        case (TIPO_CLASSIFICACAO)
          block
            real(dp) :: h, dhdu, dhdv
            call cor_do_tipo(u, v, semente, r, g, b, h, dhdu, dhdv)
          end block
        case (TIPO_ILUMINACAO)
          call pixel_iluminacao(u, v, lx, ly, lz, semente, r, g, b)
        end select
        i = (y * largura + x) * 4
        px(i + 1) = byte_rgba(r)
        px(i + 2) = byte_rgba(g)
        px(i + 3) = byte_rgba(b)
        px(i + 4) = int(-1, 1)
      end do
    end do
    !$omp end parallel do
  end subroutine gerar

  ! Apresentacao artistica do ceu, camada declarada sobre a fisica
  ! a pedido de Mateus em 2026-12-28, dica de amigo dele: a Haruna
  ! odeia a vida real, exagerar nas cores da aceite mais rapido,
  ! ceu colorido estilo No Game No Life. Saturacao, contraste,
  ! azul mais vivo e sol amarelo e vermelho exagerados no nascer
  ! e por. Reforco de Mateus em 2026-12-29, rindo: cores fortes,
  ! claras e chamativas para a Haruna ficar feliz, no ceu todo e
  ! na astronomia. Nao contamina numero validado: radiancia
  ! fisica entra, cor de apresentacao sai. Desligavel com
  ! ISHTAR_CEU_FISICO=1, que tambem desliga o exagero dos astros.
  subroutine apresentacao_ceu(r, g, b, elev_sol)
    real(dp), intent(inout) :: r, g, b
    real(dp), intent(in) :: elev_sol
    real(dp) :: luma, quente, frio, r0, g0, b0
    r0 = r; g0 = g; b0 = b
    luma = 0.2126_dp * r + 0.7152_dp * g + 0.0722_dp * b
    ! Saturacao forte em torno da luminancia, cores claras e
    ! chamativas a pedido de Mateus para a Haruna.
    r = luma + (r - luma) * 1.85_dp
    g = luma + (g - luma) * 1.85_dp
    b = luma + (b - luma) * 1.85_dp
    ! Azul vivo onde o ceu ja e azul, amarelo e vermelho fortes
    ! onde o sol baixo ja esquenta a cor.
    frio = max(0.0_dp, b - r)
    b = b + frio * 0.80_dp
    g = g + frio * 0.28_dp
    quente = max(0.0_dp, r - b) * &
             max(0.0_dp, 1.0_dp - max(0.0_dp, elev_sol) / 0.45_dp)
    r = r + quente * 1.15_dp
    g = g + quente * 0.38_dp
    b = b - quente * 0.50_dp
    ! Contraste em S suave, sem estourar o branco da nuvem.
    r = contraste_s(r); g = contraste_s(g); b = contraste_s(b)
    r = limitar(r); g = limitar(g); b = limitar(b)
    ! Forca da cor do editor: 1 e a apresentacao de antes, 0 e
    ! so a fisica mapeada. Desligado devolve a imagem anterior.
    r = r0 + (r - r0) * cor_forte
    g = g0 + (g - g0) * cor_forte
    b = b0 + (b - b0) * cor_forte
  end subroutine apresentacao_ceu

  pure function contraste_s(v) result(r)
    real(dp), intent(in) :: v
    real(dp) :: r, x
    x = max(0.0_dp, min(1.0_dp, v))
    r = x * x * (3.0_dp - 2.0_dp * x)
    r = 0.25_dp * x + 0.75_dp * r
  end function contraste_s

  ! Radiancia linear do pixel de ceu, antes do mapeamento unico
  ! do final: fundo de astros, marcha de ar e nuvem com soma por
  ! fonte e composicao atras das transmitancias. Morro da
  ! silhueta devolve radiancia negativa marcada, superficie.
  subroutine pixel_ceu_rad(x, y, largura, altura_px, tempo, elev_s, &
                           azim_s, genero, semente, rad_zenite, rad)
    integer, intent(in) :: x, y, largura, altura_px, genero
    real(dp), intent(in) :: tempo, elev_s, azim_s, rad_zenite(3)
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: rad(3)
    real(dp) :: phi, theta, d(3), sol(3), morro, lixo1, lixo2
    ! Panorama equiretangular 2:1 na convencao do sky.wgsl do Enki:
    ! u = atan2(dir.z, dir.x)/(2pi) + 0.5 e v = acos(dir.y)/pi, com
    ! y para cima. As formulas dos especialistas sao por direcao do
    ! raio; a origem do azimute gira para casar com o panorama dela.
    phi = ((real(x, dp) + 0.5_dp) / real(largura, dp) - 0.5_dp) * 2.0_dp * PI
    theta = PI / 2.0_dp - PI * (real(y, dp) + 0.5_dp) / real(altura_px, dp)
    d = [cos(theta) * cos(phi), sin(theta), cos(theta) * sin(phi)]
    sol = [cos(elev_s) * cos(azim_s), sin(elev_s), cos(elev_s) * sin(azim_s)]
    ! Silhueta de morros no horizonte, periodica no azimute para nao
    ! rasgar a emenda do panorama.
    call fbm_grad((phi + PI) / (2.0_dp * PI), 0.625_dp, 8_c_int64_t, &
                  semente, 41_c_int64_t, 5, morro, lixo1, lixo2)
    if (theta * 180.0_dp / PI < 1.5_dp * morro) then
      rad = -1.0_dp
      return
    end if
    block
      integer, parameter :: PASSOS_GENERO(10) = &
        [16, 32, 16, 32, 24, 16, 32, 16, 32, 32]
      integer :: passos_nuvem
      real(dp) :: trans_atm(3), trans_nuvem
      real(dp) :: l_fundo(3), l_corpos(3), cobertura_lua, rad_total(3)
      passos_nuvem = 1
      if (genero >= 1 .and. genero <= N_GENEROS) &
        passos_nuvem = PASSOS_GENERO(genero)
      if (genero == N_GENEROS + 1) passos_nuvem = 16
      call radiancia_ceu(d, sol, genero, semente, tempo, 32, &
                         passos_nuvem, rad, rad_zenite, x, y, &
                         trans_atm, trans_nuvem)
      if (astro_ativo) then
        ! Astros atras da atmosfera e da nuvem, composicao da
        ! receita, antes do mapeamento de tom e da apresentacao
        ! artistica do ceu colorido existente.
        call radiancia_astros(d, l_fundo, l_corpos, cobertura_lua)
        if (astro_fisico) l_fundo = l_fundo * 0.35_dp
        call compor_astros(rad, trans_atm, trans_nuvem, l_fundo, &
                           l_corpos, cobertura_lua, astro_exposicao, &
                           rad_total)
        rad = rad_total
      end if
    end block
    ! Polo do panorama sem pinwheel: perto do zenite e do nadir o
    ! azimute gira rapido por pixel e a nuvem estica em leque ao
    ! olhar para cima. Mistura para a radiancia do polo, mesma
    ! para todo azimute, em rampa de 78 a 88 graus de elevacao.
    block
      real(dp) :: peso_polo, rad_polo(3), dir_polo(3)
      peso_polo = suavizar3(78.0_dp * PI / 180.0_dp, &
                            88.0_dp * PI / 180.0_dp, abs(theta))
      if (peso_polo > 0.0_dp) then
        dir_polo = [0.0_dp, sign(1.0_dp, theta), 0.0_dp]
        call radiancia_ceu(dir_polo, sol, genero, semente, tempo, &
                           32, 1, rad_polo, rad_zenite)
        rad = rad * (1.0_dp - peso_polo) + rad_polo * peso_polo
      end if
    end block
  end subroutine pixel_ceu_rad

  subroutine pixel_ceu(x, y, largura, altura_px, tempo, elev_s, azim_s, &
                       genero, semente, rad_zenite, r, g, b)
    integer, intent(in) :: x, y, largura, altura_px, genero
    real(dp), intent(in) :: tempo, elev_s, azim_s, rad_zenite(3)
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: r, g, b
    real(dp) :: rad(3), k
    call pixel_ceu_rad(x, y, largura, altura_px, tempo, elev_s, &
                       azim_s, genero, semente, rad_zenite, rad)
    if (rad(1) < 0.0_dp) then
      r = 0.0_dp; g = 0.0_dp; b = 0.0_dp
      return
    end if
    k = k_exposicao_atual()
    r = tom_exposicao(rad(1), k)
    g = tom_exposicao(rad(2), k)
    b = tom_exposicao(rad(3), k)
    if (.not. astro_fisico) call apresentacao_ceu(r, g, b, elev_s)
  end subroutine pixel_ceu

  pure function smoothstep_dp(a, b, x) result(s)
    real(dp), intent(in) :: a, b, x
    real(dp) :: s, t
    t = max(0.0_dp, min(1.0_dp, (x - a) / (b - a)))
    s = suave(t)
  end function smoothstep_dp

  subroutine pixel_agua(u, v, tempo, lx, ly, lz, semente, comp_m, comp_n, &
                             comp_amp, comp_fase, comp_omega, comp_kx, comp_ky, &
                             ceu_ref_tom, r, g, b)
    real(dp), intent(in) :: u, v, tempo, lx, ly, lz
    integer(c_int64_t), intent(in) :: semente
    integer, intent(in) :: comp_m(N_ONDAS), comp_n(N_ONDAS)
    real(dp), intent(in) :: comp_amp(N_ONDAS), comp_fase(N_ONDAS)
    real(dp), intent(in) :: comp_omega(N_ONDAS), comp_kx(N_ONDAS), comp_ky(N_ONDAS)
    real(dp), intent(in) :: ceu_ref_tom(3)
    real(dp), intent(out) :: r, g, b
    real(dp) :: h_m, dhdx, dhdy, nx, ny, nz, inv, ndotl, ndotv, fres
    real(dp) :: hx, hy, hz, ndoth, espec, espuma, detalhe, d1, d2
    real(dp) :: dirs(3, ASTRO_MAX_SOIS), irrads(ASTRO_MAX_SOIS)
    real(dp) :: cores(3, ASTRO_MAX_SOIS), espec_rgb(3), direta_rgb(3)
    real(dp) :: peso_sol, elev_k
    integer :: n_sois, k
    call agua_campo_comp(u, v, tempo, comp_m, comp_n, comp_amp, comp_fase, &
                         comp_omega, comp_kx, comp_ky, h_m, dhdx, dhdy)
    ! Detalhe capilar artistico com gradiente analitico, escala pequena.
    call fbm_grad(u + tempo * 0.02_dp, v, 24_c_int64_t, &
                  semente, 53_c_int64_t, 4, detalhe, d1, d2)
    dhdx = dhdx + d1 * 0.012_dp / 64.0_dp
    dhdy = dhdy + d2 * 0.012_dp / 64.0_dp
    inv = 1.0_dp / sqrt(dhdx * dhdx + dhdy * dhdy + 1.0_dp)
    nx = -dhdx * inv; ny = -dhdy * inv; nz = inv
    ! Vista quase vertical sobre o tile, escolha declarada.
    ndotv = nz
    fres = fresnel_schlick(ndotv, f0_agua())
    ! Esol e brilho somados por sol, receita dos amigos: cada sol
    ! com direcao, cor e intensidade proprias. O Vk de cada celula
    ! entra onde a textura e aplicada sobre o terreno, no EET, e
    ! no passe 3D por vertice; aqui o tile e generico, sem terreno.
    ! Sem astronomia, um sol branco de intensidade 1, o de antes.
    call sois_efetivos([lx, lz, ly], dirs, irrads, cores, n_sois)
    espec_rgb = 0.0_dp; direta_rgb = 0.0_dp; ndotl = 0.0_dp
    do k = 1, n_sois
      elev_k = asin(max(-1.0_dp, min(1.0_dp, dirs(2, k))))
      if (elev_k <= -0.27_dp * PI / 180.0_dp) cycle
      peso_sol = irrads(k) / E_SOL * fracao_disco_sol(elev_k)
      if (peso_sol <= 0.0_dp) cycle
      ndotl = max(0.0_dp, nx * dirs(1, k) + ny * dirs(3, k) + &
                  nz * dirs(2, k))
      hx = dirs(1, k); hy = dirs(3, k); hz = dirs(2, k) + 1.0_dp
      inv = 1.0_dp / sqrt(hx * hx + hy * hy + hz * hz)
      hx = hx * inv; hy = hy * inv; hz = hz * inv
      ndoth = max(0.0_dp, nx * hx + ny * hy + nz * hz)
      espec = ggx_d(ndoth, 0.12_dp) * fresnel_schlick( &
        max(0.0_dp, hx * dirs(1, k) + hy * dirs(3, k) + &
            hz * dirs(2, k)), f0_agua()) &
        / max(1.0e-6_dp, 4.0_dp * ndotv) * ndotl
      espec_rgb = espec_rgb + cores(:, k) * espec * peso_sol
      direta_rgb = direta_rgb + cores(:, k) * ndotl * peso_sol
    end do
    ! Reflexo do ceu fisico precomputado uma vez por geracao no zenite.
    r = 0.05_dp + fres * ceu_ref_tom(1) * 18.0_dp + espec_rgb(1) * 1.6_dp
    g = 0.30_dp + fres * ceu_ref_tom(2) * 18.0_dp + espec_rgb(2) * 1.5_dp
    b = 0.48_dp + fres * ceu_ref_tom(3) * 18.0_dp + espec_rgb(3) * 1.2_dp
    r = r * (0.82_dp + 0.36_dp * detalhe)
    g = g * (0.82_dp + 0.36_dp * detalhe)
    b = b * (0.82_dp + 0.36_dp * detalhe)
    r = r * (0.55_dp + 0.45_dp * min(1.25_dp, direta_rgb(1)))
    g = g * (0.55_dp + 0.45_dp * min(1.25_dp, direta_rgb(2)))
    b = b * (0.55_dp + 0.45_dp * min(1.25_dp, direta_rgb(3)))
    espuma = max(0.0_dp, (h_m - 0.30_dp) * 1.8_dp) * detalhe
    r = r + espuma * 0.5_dp; g = g + espuma * 0.55_dp; b = b + espuma * 0.5_dp
  end subroutine pixel_agua

  subroutine pixel_iluminacao(u, v, lx, ly, lz, semente, r, g, b)
    real(dp), intent(in) :: u, v, lx, ly, lz
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: r, g, b
    real(dp) :: h, dhdu, dhdv, nx, ny, nz, inv, ndotl, escala
    real(dp) :: dirs(3, ASTRO_MAX_SOIS), irrads(ASTRO_MAX_SOIS)
    real(dp) :: cores(3, ASTRO_MAX_SOIS), direta_rgb(3), peso_sol, elev_k
    integer :: n_sois, k
    ! Relevo artistico: gradiente do campo escalado para normal.
    real(dp), parameter :: RELEVO = 0.55_dp
    call cor_do_tipo(u, v, semente, r, g, b, h, dhdu, dhdv)
    inv = 1.0_dp / sqrt((RELEVO * dhdu)**2 + (RELEVO * dhdv)**2 + 1.0_dp)
    nx = -RELEVO * dhdu * inv; ny = -RELEVO * dhdv * inv; nz = inv
    ! Lambert somado por sol: Ld = rho/pi soma Ek Vk max(0,N.sk),
    ! aqui sem Vk porque o tile nao tem terreno; com Vk e no
    ! gerar_campos_sois. Ambiente hemisferico artistico declarado.
    call sois_efetivos([lx, lz, ly], dirs, irrads, cores, n_sois)
    direta_rgb = 0.0_dp
    do k = 1, n_sois
      elev_k = asin(max(-1.0_dp, min(1.0_dp, dirs(2, k))))
      if (elev_k <= -0.27_dp * PI / 180.0_dp) cycle
      peso_sol = irrads(k) / E_SOL * fracao_disco_sol(elev_k)
      ndotl = max(0.0_dp, nx * dirs(1, k) + ny * dirs(3, k) + &
                  nz * dirs(2, k))
      direta_rgb = direta_rgb + cores(:, k) * PI * &
        brdf_lambert(1.0_dp) * ndotl * peso_sol * &
        max(0.0_dp, dirs(2, k) + 0.25_dp)
    end do
    escala = 0.30_dp
    r = r * (escala + direta_rgb(1))
    g = g * (escala + direta_rgb(2))
    b = b * (escala + direta_rgb(3))
  end subroutine pixel_iluminacao

  ! Superficie de agua da Ishtar a partir dos campos que ela pode usar:
  ! height, river, mask, mundo e mar. O campo water do Enki nao entra
  ! aqui, ele e so gabarito de teste do lado de quem chama. Regra:
  ! mar onde height abaixo do mar; lago em depressao fechada achada por
  ! priority-flood sobre height, componente com area entre 18000 m2 e
  ! 2,2 km2 na planicie ou 3,5 km2 acima de 120 m e profundidade maxima
  ! de 70 m; rio onde river passa de 0,04, nivel artisticamente
  ! height + 0,5 + 2 river. Saida: nivel em metros por celula, igual a
  ! height onde seco, e profundidade maior que zero onde ha agua.
  subroutine superficie_agua(n, mundo_m, mar_m, height, river, mask, &
                             nivel, profundidade, status)
    integer(c_int), intent(in) :: n
    real(c_double), intent(in) :: mundo_m, mar_m
    type(c_ptr), intent(in) :: height, river, mask, nivel, profundidade
    integer(c_int), intent(out) :: status
    real(c_float), pointer :: fh(:), fr(:), fniv(:), fprof(:)
    integer(1), pointer :: fm(:)
    real(dp), allocatable :: filled(:), heap_lev(:)
    integer, allocatable :: heap_idx(:), pilha(:), comp(:)
    logical, allocatable :: seen(:)
    integer :: nn, i, j, k, x, heap_n, pilha_n, comp_n, viz
    integer :: ii, jj
    real(dp) :: celula, lev, bed, area, max_area
    status = 0_c_int
    if (n <= 1 .or. n > 16384) then
      status = 1_c_int; return
    end if
    nn = n * n
    call c_f_pointer(height, fh, [int(nn, c_int64_t)])
    call c_f_pointer(river, fr, [int(nn, c_int64_t)])
    call c_f_pointer(mask, fm, [int(nn, c_int64_t)])
    call c_f_pointer(nivel, fniv, [int(nn, c_int64_t)])
    call c_f_pointer(profundidade, fprof, [int(nn, c_int64_t)])
    celula = mundo_m / real(n - 1, dp)
    allocate(filled(nn), heap_lev(nn), heap_idx(nn), pilha(nn), comp(nn), seen(nn))
    filled = huge(1.0_dp)
    seen = .false.
    heap_n = 0
    do j = 0, n - 1
      do i = 0, n - 1
        k = j * n + i + 1
        fniv(k) = fh(k)
        fprof(k) = 0.0_c_float
        if (fm(k) == 0_1) cycle
        if (i == 0 .or. j == 0 .or. i == n - 1 .or. j == n - 1 .or. &
            fm(k - 1) == 0_1 .or. fm(k + 1) == 0_1 .or. &
            fm(k - n) == 0_1 .or. fm(k + n) == 0_1) then
          lev = max(real(fh(k), dp), mar_m)
          if (lev < filled(k)) then
            filled(k) = lev
            call heap_empurrar(heap_idx, heap_lev, heap_n, k, lev)
          end if
        end if
      end do
    end do
    do while (heap_n > 0)
      call heap_tirar(heap_idx, heap_lev, heap_n, k, lev)
      if (lev /= filled(k)) cycle
      i = mod(k - 1, n); j = (k - 1) / n
      do viz = 1, 4
        ii = i; jj = j
        if (viz == 1) ii = i - 1
        if (viz == 2) ii = i + 1
        if (viz == 3) jj = j - 1
        if (viz == 4) jj = j + 1
        if (ii < 0 .or. ii >= n .or. jj < 0 .or. jj >= n) cycle
        x = jj * n + ii + 1
        if (fm(x) == 0_1) cycle
        if (filled(x) < huge(1.0_dp) / 2.0_dp) cycle
        lev = max(real(fh(x), dp), filled(k))
        filled(x) = lev
        call heap_empurrar(heap_idx, heap_lev, heap_n, x, lev)
      end do
    end do
    ! Mar da Ishtar.
    do k = 1, nn
      if (fm(k) /= 0_1 .and. real(fh(k), dp) < mar_m) fniv(k) = real(mar_m, c_float)
    end do
    ! Lagos: componentes de depressao fechada com criterio de area e
    ! profundidade. Sem sorteio: a Ishtar mantem todo componente que
    ! passa no criterio declarado.
    do k = 1, nn
      if (seen(k)) cycle
      if (fm(k) == 0_1) cycle
      if (.not. (filled(k) > mar_m + 0.05_dp .and. &
                 filled(k) > real(fh(k), dp) + 0.5_dp)) cycle
      lev = filled(k)
      pilha_n = 1; comp_n = 0
      pilha(1) = k; seen(k) = .true.
      bed = real(fh(k), dp)
      do while (pilha_n > 0)
        x = pilha(pilha_n); pilha_n = pilha_n - 1
        comp_n = comp_n + 1; comp(comp_n) = x
        bed = min(bed, real(fh(x), dp))
        i = mod(x - 1, n); j = (x - 1) / n
        do viz = 1, 4
          ii = i; jj = j
          if (viz == 1) ii = i - 1
          if (viz == 2) ii = i + 1
          if (viz == 3) jj = j - 1
          if (viz == 4) jj = j + 1
          if (ii < 0 .or. ii >= n .or. jj < 0 .or. jj >= n) cycle
          x = jj * n + ii + 1
          if (seen(x) .or. fm(x) == 0_1) cycle
          if (.not. (filled(x) > mar_m + 0.05_dp .and. &
                     filled(x) > real(fh(x), dp) + 0.5_dp)) cycle
          if (abs(filled(x) - lev) > 6.0_dp) cycle
          seen(x) = .true.
          pilha_n = pilha_n + 1; pilha(pilha_n) = x
        end do
      end do
      area = real(comp_n, dp) * celula * celula
      if (lev >= 120.0_dp) then
        max_area = 3500000.0_dp
      else
        max_area = 2200000.0_dp
      end if
      if (area >= 18000.0_dp .and. area <= max_area .and. &
          lev - bed <= 70.0_dp) then
        do i = 1, comp_n
          fniv(comp(i)) = max(fniv(comp(i)), real(lev, c_float))
        end do
      end if
    end do
    ! Rio: o campo river do Enki diz onde o canal foi gerado, a Ishtar
    ! apresenta a agua no canal com profundidade artistica declarada.
    do k = 1, nn
      if (fm(k) /= 0_1 .and. real(fr(k), dp) > 0.04_dp) then
        lev = real(fh(k), dp) + 0.5_dp + 2.0_dp * real(fr(k), dp)
        fniv(k) = max(fniv(k), real(lev, c_float))
      end if
      fprof(k) = max(0.0_c_float, fniv(k) - fh(k))
      if (fm(k) == 0_1) fprof(k) = 0.0_c_float
    end do
    deallocate(filled, heap_lev, heap_idx, pilha, comp, seen)
  end subroutine superficie_agua

  subroutine heap_empurrar(heap_idx, heap_lev, heap_n, idx, lev)
    integer, intent(inout) :: heap_idx(:), heap_n
    real(dp), intent(inout) :: heap_lev(:)
    integer, intent(in) :: idx
    real(dp), intent(in) :: lev
    integer :: pos, pai, tmp_i
    real(dp) :: tmp_l
    heap_n = heap_n + 1
    heap_idx(heap_n) = idx; heap_lev(heap_n) = lev
    pos = heap_n
    do while (pos > 1)
      pai = pos / 2
      if (heap_lev(pai) <= heap_lev(pos)) exit
      tmp_i = heap_idx(pai); heap_idx(pai) = heap_idx(pos); heap_idx(pos) = tmp_i
      tmp_l = heap_lev(pai); heap_lev(pai) = heap_lev(pos); heap_lev(pos) = tmp_l
      pos = pai
    end do
  end subroutine heap_empurrar

  subroutine heap_tirar(heap_idx, heap_lev, heap_n, idx, lev)
    integer, intent(inout) :: heap_idx(:), heap_n
    real(dp), intent(inout) :: heap_lev(:)
    integer, intent(out) :: idx
    real(dp), intent(out) :: lev
    integer :: pos, filho, tmp_i
    real(dp) :: tmp_l
    idx = heap_idx(1); lev = heap_lev(1)
    heap_idx(1) = heap_idx(heap_n); heap_lev(1) = heap_lev(heap_n)
    heap_n = heap_n - 1
    pos = 1
    do while (2 * pos <= heap_n)
      filho = 2 * pos
      if (filho < heap_n .and. heap_lev(filho + 1) < heap_lev(filho)) filho = filho + 1
      if (heap_lev(pos) <= heap_lev(filho)) exit
      tmp_i = heap_idx(pos); heap_idx(pos) = heap_idx(filho); heap_idx(filho) = tmp_i
      tmp_l = heap_lev(pos); heap_lev(pos) = heap_lev(filho); heap_lev(filho) = tmp_l
      pos = filho
    end do
  end subroutine heap_tirar

  ! Mapa de normais da agua da Ishtar, RGBA8 com normal codificada em
  ! RGB, do gradiente analitico do campo de ondas com dispersao.
  subroutine gerar_normal_agua(semente, largura, altura_px, tempo, saida, status)
    integer(c_int64_t), intent(in) :: semente
    integer(c_int), intent(in) :: largura, altura_px
    real(c_float), intent(in) :: tempo
    type(c_ptr), intent(in) :: saida
    integer(c_int), intent(out) :: status
    integer(1), pointer :: px(:)
    integer :: x, y, i
    real(dp) :: u, v, h_m, dhdx, dhdy, inv, nx, ny, nz
    real(dp) :: detalhe, d1, d2
    integer :: comp_m(N_ONDAS), comp_n(N_ONDAS)
    real(dp) :: comp_amp(N_ONDAS), comp_fase(N_ONDAS)
    real(dp) :: comp_omega(N_ONDAS), comp_kx(N_ONDAS), comp_ky(N_ONDAS)
    status = 0_c_int
    if (.not. dimensao_ok(largura, altura_px)) then
      status = 1_c_int; return
    end if
    call preparar_ondas(semente, comp_m, comp_n, comp_amp, comp_fase, &
                        comp_omega, comp_kx, comp_ky)
    call c_f_pointer(saida, px, [int(largura, c_int64_t) * int(altura_px, c_int64_t) * 4_c_int64_t])
    !$omp parallel do schedule(static) collapse(2) &
    !$omp& private(x, y, u, v, h_m, dhdx, dhdy, inv, nx, ny, nz, detalhe, d1, d2, i) &
    !$omp& if(int(largura, c_int64_t) * int(altura_px, c_int64_t) > 16384_c_int64_t)
    do y = 0, altura_px - 1
      do x = 0, largura - 1
        u = real(x, dp) / real(largura, dp)
        v = real(y, dp) / real(altura_px, dp)
        call agua_campo_comp(u, v, real(tempo, dp), comp_m, comp_n, &
                             comp_amp, comp_fase, comp_omega, comp_kx, &
                             comp_ky, h_m, dhdx, dhdy)
        call fbm_grad(u + real(tempo, dp) * 0.02_dp, v, 24_c_int64_t, &
                      semente, 53_c_int64_t, 4, detalhe, d1, d2)
        dhdx = dhdx + d1 * 0.012_dp / 64.0_dp
        dhdy = dhdy + d2 * 0.012_dp / 64.0_dp
        inv = 1.0_dp / sqrt(dhdx * dhdx + dhdy * dhdy + 1.0_dp)
        nx = -dhdx * inv; ny = inv; nz = -dhdy * inv
        i = (y * largura + x) * 4
        px(i + 1) = byte_normal(nx)
        px(i + 2) = byte_normal(ny)
        px(i + 3) = byte_normal(nz)
        px(i + 4) = int(-1, 1)
      end do
    end do
    !$omp end parallel do
  end subroutine gerar_normal_agua

  ! Classificacao e iluminacao a partir dos campos reais do Enki.
  ! Contrato lido em Enki-Open-WorldGenerator, src/terrain/mod.rs:
  ! World { n, world (m), sea (m), height Vec<f32> (m),
  ! river Vec<f32> (0..1), temp Vec<f32> (0..1), humid Vec<f32> (0..1),
  ! color, mask Vec<u8> }. Indice j*n+i, celula world/(n-1).
  ! O campo water do Enki nao entra: agua apresentada e so da Ishtar,
  ! pela regra de superficie_agua, e water e gabarito de teste fora.
  ! Aqui os campos entram como f32 por ponteiro, sem copiar o World.
  ! Inclinação por diferenca central na grade, em m/m, mesmo metodo do
  ! World::grad do Enki. Limiares de bioma: escolha artistica declarada,
  ! para a Haruna ajustar contra o biomes.rs dela.
  subroutine gerar_campos(n, mundo_m, mar_m, height, river, temp, humid, &
                          mask, iluminar, sol_elev, sol_azim, saida, status)
    integer(c_int), intent(in) :: n, iluminar
    real(c_double), intent(in) :: mundo_m, mar_m
    real(c_float), intent(in) :: sol_elev, sol_azim
    type(c_ptr), intent(in) :: height, river, temp, humid, mask, saida
    integer(c_int), intent(out) :: status
    real(c_float), pointer :: fh(:), fr(:), ft(:), fu(:)
    real(c_float), allocatable, target :: nivel(:), prof(:), vis(:)
    integer(c_int) :: status_sup
    integer(1), pointer :: fm(:), px(:)
    integer :: i, j, i0, i1, j0, j1, idx
    real(dp) :: celula, h, agua_nivel, rio, temperatura, umidade
    real(dp) :: dhdx, dhdy, incl, r, g, b, lx, ly, lz, nx, ny, nz, inv, ndotl, escala
    real(dp) :: ambiente, direta, detx, dety
    logical :: tem_mask

    status = 0_c_int
    if (n <= 1 .or. n > 16384) then
      status = 1_c_int; return
    end if
    call c_f_pointer(height, fh, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(river, fr, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(temp, ft, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(humid, fu, [int(n, c_int64_t) * int(n, c_int64_t)])
    tem_mask = .true.
    call c_f_pointer(mask, fm, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(saida, px, [int(n, c_int64_t) * int(n, c_int64_t) * 4_c_int64_t])
    allocate(nivel(int(n, c_int64_t) * int(n, c_int64_t)), &
             prof(int(n, c_int64_t) * int(n, c_int64_t)), &
             vis(int(n, c_int64_t) * int(n, c_int64_t)))
    call superficie_agua(n, mundo_m, mar_m, height, river, mask, &
                         c_loc(nivel), c_loc(prof), status_sup)
    if (status_sup /= 0_c_int) then
      status = status_sup; return
    end if
    vis = 1.0_c_float
    if (iluminar == 1_c_int) then
      call sombra_solar(n, mundo_m, height, mask, sol_elev, sol_azim, &
                        c_loc(vis), status_sup)
      if (status_sup /= 0_c_int) then
        status = status_sup; return
      end if
    end if
    celula = mundo_m / real(n - 1, dp)
    lx = cos(real(sol_elev, dp)) * cos(real(sol_azim, dp))
    ly = cos(real(sol_elev, dp)) * sin(real(sol_azim, dp))
    lz = sin(real(sol_elev, dp))

    !$omp parallel do schedule(static) collapse(2) &
    !$omp& private(i, j, i0, i1, j0, j1, idx, h, agua_nivel, rio, temperatura, &
    !$omp& umidade, dhdx, dhdy, incl, r, g, b, nx, ny, nz, inv, ndotl, escala, &
    !$omp& ambiente, direta, detx, dety) &
    !$omp& if(int(n, c_int64_t) * int(n, c_int64_t) > 16384_c_int64_t)
    do j = 0, n - 1
      do i = 0, n - 1
        idx = j * n + i + 1
        if (tem_mask .and. fm(idx) == 0_1) then
          r = 0.05_dp; g = 0.05_dp; b = 0.08_dp
        else
          h = real(fh(idx), dp)
          agua_nivel = real(nivel(idx), dp)
          rio = limitar(real(fr(idx), dp))
          temperatura = limitar(real(ft(idx), dp))
          umidade = limitar(real(fu(idx), dp))
          i0 = max(0, i - 1); i1 = min(n - 1, i + 1)
          j0 = max(0, j - 1); j1 = min(n - 1, j + 1)
          dhdx = (real(fh(j * n + i1 + 1), dp) - real(fh(j * n + i0 + 1), dp)) / &
                 (real(i1 - i0, dp) * celula)
          dhdy = (real(fh(j1 * n + i + 1), dp) - real(fh(j0 * n + i + 1), dp)) / &
                 (real(j1 - j0, dp) * celula)
          incl = sqrt(dhdx * dhdx + dhdy * dhdy)
          call cor_campos(h, agua_nivel, mar_m, rio, temperatura, umidade, incl, &
                          real(i, dp) * celula, real(j, dp) * celula, celula, &
                          r, g, b, detx, dety)
          dhdx = dhdx + detx; dhdy = dhdy + dety
          if (iluminar /= 0_c_int) then
            inv = 1.0_dp / sqrt(dhdx * dhdx + dhdy * dhdy + 1.0_dp)
            nx = -dhdx * inv; ny = -dhdy * inv; nz = inv
            ndotl = max(0.0_dp, nx * lx + ny * ly + nz * lz)
            ! Ambiente hemisferico cai com o sol abaixo do horizonte
            ! e a direta e multiplicada pela visibilidade da sombra
            ! do terreno: noite sem direta, vale em sombra so com
            ! ambiente. Energia nunca negativa por construcao.
            ambiente = 0.30_dp * max(0.08_dp, min(1.0_dp, lz + 0.35_dp))
            direta = PI * brdf_lambert(1.0_dp) * ndotl * &
                     max(0.0_dp, lz) * real(vis(idx), dp)
            escala = ambiente + direta
            r = r * escala; g = g * escala; b = b * escala
          end if
        end if
        px((idx - 1) * 4 + 1) = byte_rgba(r)
        px((idx - 1) * 4 + 2) = byte_rgba(g)
        px((idx - 1) * 4 + 3) = byte_rgba(b)
        px((idx - 1) * 4 + 4) = int(-1, 1)
      end do
    end do
    !$omp end parallel do
  end subroutine gerar_campos

  ! Tipo iluminado somando a direta de cada sol, receita dos
  ! amigos em 2026-12-29: para cada sol k com elevacao maior que
  ! -0,27 grau, Vk e a fracao do disco visivel na celula, sombra
  ! de terreno e copas daquele sol calculada por quem chama, e
  ! Ld = rho/pi soma_k Ek Tatm,k Tnuvem,k Vk max(0, N.sk). Tatm e
  ! Tnuvem entram dobrados na intensidade relativa que quem chama
  ! entrega, declaracao do EET. Um sol branco de intensidade 1
  ! reproduz o gerar_campos iluminado de antes, byte a byte no
  ! mesmo build. Ambiente hemisferico pelo sol mais alto.
  subroutine gerar_campos_sois(n, mundo_m, mar_m, height, river, temp, &
                               humid, mask, n_sois, elevs, azims, &
                               intensidades, cores, visibilidades, &
                               saida, status)
    integer(c_int), intent(in) :: n, n_sois
    real(c_double), intent(in) :: mundo_m, mar_m
    type(c_ptr), intent(in) :: height, river, temp, humid, mask, saida
    type(c_ptr), intent(in) :: elevs, azims, intensidades, cores
    type(c_ptr), intent(in) :: visibilidades
    integer(c_int), intent(out) :: status
    real(c_float), pointer :: fh(:), fr(:), ft(:), fu(:)
    real(c_float), pointer :: fe(:), fa(:), fi(:), fc(:), fv(:)
    real(c_float), allocatable, target :: nivel(:), prof(:)
    integer(c_int) :: status_sup
    integer(1), pointer :: fm(:), px(:)
    integer :: i, j, i0, i1, j0, j1, idx, k, ns
    real(dp) :: celula, h, agua_nivel, rio, temperatura, umidade
    real(dp) :: dhdx, dhdy, incl, r, g, b, nx, ny, nz, inv
    real(dp) :: ambiente, lz_max, direta(3), lx, ly, lz, ndotl, peso
    real(dp) :: detx, dety
    status = 0_c_int
    if (n <= 1 .or. n > 16384 .or. n_sois < 1 .or. n_sois > ASTRO_MAX_SOIS) then
      status = 1_c_int; return
    end if
    ns = int(n_sois)
    call c_f_pointer(height, fh, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(river, fr, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(temp, ft, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(humid, fu, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(mask, fm, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(elevs, fe, [ns])
    call c_f_pointer(azims, fa, [ns])
    call c_f_pointer(intensidades, fi, [ns])
    call c_f_pointer(cores, fc, [3 * ns])
    call c_f_pointer(visibilidades, fv, &
                     [int(ns, c_int64_t) * int(n, c_int64_t) * &
                      int(n, c_int64_t)])
    call c_f_pointer(saida, px, [int(n, c_int64_t) * int(n, c_int64_t) * 4_c_int64_t])
    allocate(nivel(int(n, c_int64_t) * int(n, c_int64_t)), &
             prof(int(n, c_int64_t) * int(n, c_int64_t)))
    call superficie_agua(n, mundo_m, mar_m, height, river, mask, &
                         c_loc(nivel), c_loc(prof), status_sup)
    if (status_sup /= 0_c_int) then
      status = status_sup; return
    end if
    celula = mundo_m / real(n - 1, dp)
    lz_max = -1.0_dp
    do k = 1, ns
      lz_max = max(lz_max, sin(real(fe(k), dp)))
    end do
    ambiente = 0.30_dp * max(0.08_dp, min(1.0_dp, lz_max + 0.35_dp))
    !$omp parallel do schedule(static) collapse(2) &
    !$omp& private(i, j, i0, i1, j0, j1, idx, k, h, agua_nivel, rio, &
    !$omp& temperatura, umidade, dhdx, dhdy, incl, r, g, b, nx, ny, nz, &
    !$omp& inv, direta, lx, ly, lz, ndotl, peso, detx, dety) &
    !$omp& if(int(n, c_int64_t) * int(n, c_int64_t) > 16384_c_int64_t)
    do j = 0, n - 1
      do i = 0, n - 1
        idx = j * n + i + 1
        if (fm(idx) == 0_1) then
          r = 0.05_dp; g = 0.05_dp; b = 0.08_dp
        else
          h = real(fh(idx), dp)
          agua_nivel = real(nivel(idx), dp)
          rio = limitar(real(fr(idx), dp))
          temperatura = limitar(real(ft(idx), dp))
          umidade = limitar(real(fu(idx), dp))
          i0 = max(0, i - 1); i1 = min(n - 1, i + 1)
          j0 = max(0, j - 1); j1 = min(n - 1, j + 1)
          dhdx = (real(fh(j * n + i1 + 1), dp) - real(fh(j * n + i0 + 1), dp)) / &
                 (real(i1 - i0, dp) * celula)
          dhdy = (real(fh(j1 * n + i + 1), dp) - real(fh(j0 * n + i + 1), dp)) / &
                 (real(j1 - j0, dp) * celula)
          incl = sqrt(dhdx * dhdx + dhdy * dhdy)
          call cor_campos(h, agua_nivel, mar_m, rio, temperatura, umidade, incl, &
                          real(i, dp) * celula, real(j, dp) * celula, celula, &
                          r, g, b, detx, dety)
          dhdx = dhdx + detx; dhdy = dhdy + dety
          inv = 1.0_dp / sqrt(dhdx * dhdx + dhdy * dhdy + 1.0_dp)
          nx = -dhdx * inv; ny = -dhdy * inv; nz = inv
          direta = 0.0_dp
          do k = 1, ns
            if (real(fe(k), dp) <= -0.27_dp * PI / 180.0_dp) cycle
            lx = cos(real(fe(k), dp)) * cos(real(fa(k), dp))
            ly = cos(real(fe(k), dp)) * sin(real(fa(k), dp))
            lz = sin(real(fe(k), dp))
            ndotl = max(0.0_dp, nx * lx + ny * ly + nz * lz)
            peso = PI * brdf_lambert(1.0_dp) * ndotl * &
                   max(0.0_dp, lz) * real(fi(k), dp) * &
                   real(fv((k - 1) * n * n + idx), dp)
            direta(1) = direta(1) + peso * real(fc((k - 1) * 3 + 1), dp)
            direta(2) = direta(2) + peso * real(fc((k - 1) * 3 + 2), dp)
            direta(3) = direta(3) + peso * real(fc((k - 1) * 3 + 3), dp)
          end do
          r = r * (ambiente + direta(1))
          g = g * (ambiente + direta(2))
          b = b * (ambiente + direta(3))
        end if
        px((idx - 1) * 4 + 1) = byte_rgba(r)
        px((idx - 1) * 4 + 2) = byte_rgba(g)
        px((idx - 1) * 4 + 3) = byte_rgba(b)
        px((idx - 1) * 4 + 4) = int(-1, 1)
      end do
    end do
    !$omp end parallel do
    deallocate(nivel, prof)
  end subroutine gerar_campos_sois

  ! Cor do terreno com textura de material: pesos suaves por
  ! altitude, inclinacao, temperatura e umidade escolhem os dois
  ! materiais dominantes entre grama, terra, areia, pedra, rocha
  ! e neve, amostrados nas coordenadas do mundo em metros. O
  ! detalhe fino some com a celula grande, LOD declarado contra
  ! aliasing em mundo de grade 8100 visto de longe. Devolve o
  ! gradiente do detalhe para perturbar a normal da iluminacao.
  pure subroutine cor_campos(h, agua_nivel, mar_m, rio, temperatura, &
                             umidade, incl, x_m, y_m, celula_m, &
                             r, g, b, detx, dety)
    real(dp), intent(in) :: h, agua_nivel, mar_m, rio, temperatura
    real(dp), intent(in) :: umidade, incl, x_m, y_m, celula_m
    real(dp), intent(out) :: r, g, b, detx, dety
    real(dp) :: profundidade, altitude, pesos(6), soma, fino
    real(dp) :: r1, g1, b1, a1, gx1, gy1, r2, g2, b2, a2, gx2, gy2
    real(dp) :: u, v, t, lixo_alfa
    integer :: m, m1, m2
    profundidade = agua_nivel - h
    altitude = h - mar_m
    detx = 0.0_dp; dety = 0.0_dp
    if (profundidade > 0.05_dp .or. altitude < 0.0_dp) then
      r = 0.04_dp; g = 0.22_dp; b = 0.42_dp
      call misturar(r, g, b, 0.25_dp, 0.55_dp, 0.62_dp, &
                    exp(-max(0.0_dp, profundidade) * 0.08_dp))
      return
    end if
    pesos = 0.0_dp
    pesos(MAT_GRAMA) = 0.55_dp + 1.2_dp * umidade &
      * (1.0_dp - faixa(incl, 0.35_dp, 0.85_dp)) &
      * (1.0_dp - faixa(altitude, 900.0_dp, 1700.0_dp))
    pesos(MAT_TERRA) = 0.05_dp + faixa(0.45_dp - umidade, 0.0_dp, 0.45_dp) &
      + 0.35_dp * faixa(incl, 0.25_dp, 0.70_dp)
    pesos(MAT_AREIA) = 1.6_dp * (1.0_dp - faixa(altitude, 1.0_dp, 9.0_dp)) &
      + 0.8_dp * faixa(temperatura - 0.62_dp, 0.0_dp, 0.30_dp) &
      * faixa(0.35_dp - umidade, 0.0_dp, 0.35_dp)
    pesos(MAT_PEDRA) = 0.9_dp * faixa(incl, 0.45_dp, 1.00_dp) &
      + 0.45_dp * faixa(altitude, 650.0_dp, 1400.0_dp)
    pesos(MAT_ROCHA) = 1.5_dp * faixa(incl, 0.75_dp, 1.45_dp) &
      + 0.35_dp * faixa(altitude, 1200.0_dp, 2100.0_dp)
    pesos(MAT_NEVE) = 1.8_dp * faixa(0.24_dp - temperatura, 0.0_dp, 0.24_dp) &
      + 1.7_dp * faixa(altitude, 1500.0_dp, 2300.0_dp)
    m1 = 1; m2 = 2
    do m = 1, 6
      if (pesos(m) > pesos(m1)) then
        m2 = m1; m1 = m
      else if (m /= m1 .and. pesos(m) > pesos(m2)) then
        m2 = m
      end if
    end do
    soma = pesos(m1) + pesos(m2)
    t = pesos(m2) / max(1.0e-9_dp, soma)
    fino = limitar(7.0_dp / max(1.0_dp, celula_m))
    fino = 0.15_dp + 0.85_dp * fino
    u = x_m / 24.0_dp; v = y_m / 24.0_dp
    call material_campo(m1, u, v, 29_c_int64_t, fino, r1, g1, b1, a1, gx1, gy1, lixo_alfa)
    call material_campo(m2, u, v, 29_c_int64_t, fino, r2, g2, b2, a2, gx2, gy2, lixo_alfa)
    r = r1 * (1.0_dp - t) + r2 * t
    g = g1 * (1.0_dp - t) + g2 * t
    b = b1 * (1.0_dp - t) + b2 * t
    ! LOD de longe: celula grande mistura a textura para a cor
    ! media do material, sem ruido de mapa nem aliasing.
    block
      real(dp) :: contraste, mr, mg, mb
      real(dp), parameter :: medias(3, 6) = reshape([ &
        0.28_dp, 0.62_dp, 0.20_dp, 0.50_dp, 0.34_dp, 0.20_dp, &
        0.94_dp, 0.78_dp, 0.48_dp, 0.55_dp, 0.58_dp, 0.62_dp, &
        0.54_dp, 0.46_dp, 0.40_dp, 0.92_dp, 0.96_dp, 1.0_dp], [3, 6])
      contraste = 0.30_dp + 0.70_dp * limitar(9.0_dp / max(1.0_dp, celula_m))
      mr = medias(1, m1) * (1.0_dp - t) + medias(1, m2) * t
      mg = medias(2, m1) * (1.0_dp - t) + medias(2, m2) * t
      mb = medias(3, m1) * (1.0_dp - t) + medias(3, m2) * t
      r = mr + (r - mr) * contraste
      g = mg + (g - mg) * contraste
      b = mb + (b - mb) * contraste
    end block
    detx = (gx1 * (1.0_dp - t) + gx2 * t) * 0.30_dp / 24.0_dp * fino
    dety = (gy1 * (1.0_dp - t) + gy2 * t) * 0.30_dp / 24.0_dp * fino
    if (rio > 0.15_dp) then
      call misturar(r, g, b, 0.15_dp, 0.42_dp, 0.58_dp, min(0.85_dp, rio))
    end if
  end subroutine cor_campos

  ! Posicao do sol por angulo horario esferico. Parametros declarados:
  ! latitude e declinacao em graus sao do mundo, nao de um lugar real;
  ! quem chama escolhe. Convencao: x para leste, y (linha j) para sul,
  ! vetor para o sol (cos elev cos azim, cos elev sin azim, sin elev)
  ! em (x, y, cima). Hora solar local, sem equacao do tempo nem fuso.
  pure subroutine sol_posicao(hora, lat_graus, decl_graus, elev, azim)
    real(dp), intent(in) :: hora, lat_graus, decl_graus
    real(dp), intent(out) :: elev, azim
    real(dp) :: lat, decl, ang_horario, x_leste, y_sul, z_cima
    lat = lat_graus * PI / 180.0_dp
    decl = decl_graus * PI / 180.0_dp
    ang_horario = (hora - 12.0_dp) * PI / 12.0_dp
    x_leste = -cos(decl) * sin(ang_horario)
    y_sul = -(sin(decl) * cos(lat) - cos(decl) * sin(lat) * cos(ang_horario))
    z_cima = sin(lat) * sin(decl) + cos(lat) * cos(decl) * cos(ang_horario)
    elev = asin(max(-1.0_dp, min(1.0_dp, z_cima)))
    azim = atan2(y_sul, x_leste)
  end subroutine sol_posicao

  ! Sol por latitude e dia do ano, formulas do especialista:
  ! declinacao -23,44 cos(360 (N+10)/365) graus, angulo horario
  ! 15 graus por hora solar. Equacao do tempo opcional so quando a
  ! entrada e hora de relogio, com longitude e fuso declarados.
  pure subroutine sol_posicao_dia(hora, lat_graus, dia, longitude, &
                                  long_fuso, hora_relogio, elev, azim)
    real(dp), intent(in) :: hora, lat_graus, longitude, long_fuso
    integer, intent(in) :: dia, hora_relogio
    real(dp), intent(out) :: elev, azim
    real(dp) :: decl, hora_solar, b, eot
    decl = -23.44_dp * cos(2.0_dp * PI * real(dia + 10, dp) / 365.0_dp)
    hora_solar = hora
    if (hora_relogio /= 0) then
      b = 2.0_dp * PI * real(dia - 81, dp) / 364.0_dp
      eot = 9.87_dp * sin(2.0_dp * b) - 7.53_dp * cos(b) - &
            1.5_dp * sin(b)
      hora_solar = hora + (4.0_dp * (longitude - long_fuso) + eot) / 60.0_dp
    end if
    call sol_posicao(hora_solar, lat_graus, decl, elev, azim)
  end subroutine sol_posicao_dia

  ! Manning em canal: V = (1/n) R^(2/3) sqrt(declive).
  pure function velocidade_manning(raio_hidraulico, n_manning, declive) result(v)
    real(dp), intent(in) :: raio_hidraulico, n_manning, declive
    real(dp) :: v
    v = (1.0_dp / n_manning) * raio_hidraulico**(2.0_dp / 3.0_dp) * &
        sqrt(max(0.0_dp, declive))
  end function velocidade_manning

  pure function bilinear_dp(campo, n, x, y) result(v)
    real(dp), intent(in) :: campo(:)
    integer, intent(in) :: n
    real(dp), intent(in) :: x, y
    real(dp) :: v, fx, fy
    integer :: i0, j0, i1, j1
    if (x < 0.0_dp .or. y < 0.0_dp .or. x > real(n - 1, dp) .or. &
        y > real(n - 1, dp)) then
      v = -1.0e6_dp
      return
    end if
    i0 = min(n - 2, max(0, floor(x))); i1 = i0 + 1
    j0 = min(n - 2, max(0, floor(y))); j1 = j0 + 1
    fx = x - real(i0, dp); fy = y - real(j0, dp)
    v = campo(j0 * n + i0 + 1) * (1.0_dp - fx) * (1.0_dp - fy) + &
        campo(j0 * n + i1 + 1) * fx * (1.0_dp - fy) + &
        campo(j1 * n + i0 + 1) * (1.0_dp - fx) * fy + &
        campo(j1 * n + i1 + 1) * fx * fy
  end function bilinear_dp

  ! Visibilidade do sol direto por celula, 0 sombra total e 1 sol
  ! pleno, oclusao do terreno na regiao inteira que entra. Varredura
  ! de horizonte em O(n^2): S(x) e a altura oclusora projetada na
  ! celula, S(x) = max(h(x+d), S(x+d)) - tan(elev) * celula, com d de
  ! uma celula na direcao horizontal do sol e amostra bilinear. A
  ! ordem de varredura segue o sinal da direcao, entao o vizinho
  ! adiante ja esta calculado. Fora da regiao nao oclui: sombra longa
  ! de fora pede halo de quem chama, declarado. Penumbra suave por
  ! logistica na diferenca de altura, largura artistica declarada.
  ! Sol com elevacao ate -0,27 grau ainda entra, disco parcial
  ! pela fracao_disco_sol; abaixo disso visibilidade zero.
  subroutine sombra_solar(n, mundo_m, height, mask, sol_elev, sol_azim, &
                          visibilidade, status)
    integer(c_int), intent(in) :: n
    real(c_double), intent(in) :: mundo_m
    real(c_float), intent(in) :: sol_elev, sol_azim
    type(c_ptr), intent(in) :: height, mask, visibilidade
    integer(c_int), intent(out) :: status
    real(c_float), pointer :: fh(:), fvis(:)
    integer(1), pointer :: fm(:)
    real(dp), allocatable :: h(:), occ(:), dist_occ(:)
    integer :: i, j, idx, i_ini, i_fim, i_passo, j_ini, j_fim, j_passo
    real(dp) :: celula, elev, dx, dy, tang, adiante, largura
    status = 0_c_int
    if (n <= 1 .or. n > 16384) then
      status = 1_c_int; return
    end if
    call c_f_pointer(height, fh, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(mask, fm, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(visibilidade, fvis, &
                     [int(n, c_int64_t) * int(n, c_int64_t)])
    elev = real(sol_elev, dp)
    if (elev <= -0.27_dp * PI / 180.0_dp) then
      fvis = 0.0_c_float
      return
    end if
    allocate(h(int(n, c_int64_t) * int(n, c_int64_t)), &
             occ(int(n, c_int64_t) * int(n, c_int64_t)), &
             dist_occ(int(n, c_int64_t) * int(n, c_int64_t)))
    h = real(fh, dp)
    ! Sentinela perto do terreno: canto ainda nao calculado no
    ! bilinear nao pode envenenar a amostra com peso minusculo.
    occ = minval(h) - 10000.0_dp
    dist_occ = 0.0_dp
    celula = mundo_m / real(n - 1, dp)
    dx = cos(real(sol_azim, dp)); dy = sin(real(sol_azim, dp))
    tang = tan(min(max(elev, 0.0_dp), 1.45_dp))
    if (dx >= 0.0_dp) then
      i_ini = n - 1; i_fim = 0; i_passo = -1
    else
      i_ini = 0; i_fim = n - 1; i_passo = 1
    end if
    if (dy >= 0.0_dp) then
      j_ini = n - 1; j_fim = 0; j_passo = -1
    else
      j_ini = 0; j_fim = n - 1; j_passo = 1
    end if
    do j = j_ini, j_fim, j_passo
      do i = i_ini, i_fim, i_passo
        idx = j * n + i + 1
        ! Terreno adiante so entra como oclusor se estiver acima da
        ! celula; plano adiante nao pode resetar a sombra que decai.
        adiante = bilinear_dp(h, n, real(i, dp) + dx, real(j, dp) + dy)
        if (adiante <= h(idx)) adiante = -1.0e6_dp
        block
          real(dp) :: occ_ant, dist_ant, curvatura
          occ_ant = bilinear_dp(occ, n, real(i, dp) + dx, real(j, dp) + dy)
          dist_ant = bilinear_dp(dist_occ, n, real(i, dp) + dx, &
                                 real(j, dp) + dy)
          if (dist_ant < 0.0_dp) dist_ant = 0.0_dp
          ! Curvatura da Terra: oclusor longe abaixa d^2/(2R),
          ! incremento por passo da varredura.
          curvatura = ((dist_ant + celula)**2 - dist_ant**2) / &
                      (2.0_dp * 6371000.0_dp)
          if (adiante >= occ_ant) then
            dist_occ(idx) = celula
            adiante = adiante - tang * celula
          else
            dist_occ(idx) = dist_ant + celula
            adiante = occ_ant - tang * celula - curvatura
          end if
        end block
        occ(idx) = adiante
        largura = max(2.0_dp, 0.35_dp * celula)
        if (fm(idx) == 0_1) then
          fvis(idx) = 0.0_c_float
        else
          fvis(idx) = real(fracao_disco_sol(elev) / (1.0_dp + &
            exp(max(-60.0_dp, min(60.0_dp, (adiante - h(idx)) / largura)))), &
            c_float)
        end if
      end do
    end do
    deallocate(h, occ, dist_occ)
  end subroutine sombra_solar

  ! Fluxo da agua da Ishtar por aguas rasas bem balanceadas, equacoes
  ! trazidas por Mateus de especialista anonimo em 2026-12-28:
  ! estado U = (h, hu, hw), fundo b = height, eta = h + b = nivel da
  ! superficie que a Ishtar decidiu, h inicial = profundidade.
  ! Reconstrucao hidrostatica entre celulas, fluxo de Rusanov com
  ! correcao de pressao, avanco explicito com CFL 0,4, atrito de
  ! Manning com mapa n(x,z) apos cada passo, velocidade zero se
  ! h < 1e-4. Mapa declarado por quem chama a partir do leito.
  ! Lago parado sobre fundo irregular se mantem parado e a massa se
  ! conserva a menos da fronteira reflexiva declarada: vizinho fora
  ! da mascara ou do dominio entra como a propria celula. Sem fonte
  ! de entrada: rio escoa e drena durante o tempo simulado, o campo
  ! devolvido e a velocidade no fim dos passos pedidos. Quem chama
  ! escolhe os passos pelo orcamento da regiao visivel.
  subroutine fluxo_agua(n, mundo_m, height, river, mask, nivel, &
                        profundidade, manning, passos, vx, vy, &
                        h_final, tempo_simulado, cfl_max, status)
    integer(c_int), intent(in) :: n, passos
    real(c_double), intent(in) :: mundo_m
    type(c_ptr), intent(in) :: height, river, mask, nivel, profundidade
    type(c_ptr), intent(in) :: manning, vx, vy, h_final, tempo_simulado
    type(c_ptr), intent(in) :: cfl_max
    integer(c_int), intent(out) :: status
    real(c_float), pointer :: fh(:), fr(:), fniv(:), fprof(:), fvx(:), fvy(:)
    real(c_float), pointer :: fman(:), fhf(:)
    real(c_double), pointer :: ftempo, fcfl
    integer(1), pointer :: fm(:)
    real(dp), allocatable :: h(:), hu(:), hw(:), fundo(:), du(:,:)
    integer :: i, j, idx, passo, nn, paridade
    real(dp) :: celula, dt, vmax, vel
    real(dp), parameter :: G = 9.80665_dp
    status = 0_c_int
    if (n <= 1 .or. n > 16384 .or. passos < 0) then
      status = 1_c_int; return
    end if
    nn = n * n
    call c_f_pointer(height, fh, [int(nn, c_int64_t)])
    call c_f_pointer(river, fr, [int(nn, c_int64_t)])
    call c_f_pointer(mask, fm, [int(nn, c_int64_t)])
    call c_f_pointer(nivel, fniv, [int(nn, c_int64_t)])
    call c_f_pointer(profundidade, fprof, [int(nn, c_int64_t)])
    call c_f_pointer(manning, fman, [int(nn, c_int64_t)])
    call c_f_pointer(tempo_simulado, ftempo)
    call c_f_pointer(cfl_max, fcfl)
    call c_f_pointer(h_final, fhf, [int(nn, c_int64_t)])
    ftempo = 0.0_c_double; fcfl = 0.0_c_double
    call c_f_pointer(vx, fvx, [int(nn, c_int64_t)])
    call c_f_pointer(vy, fvy, [int(nn, c_int64_t)])
    celula = mundo_m / real(n - 1, dp)
    allocate(h(nn), hu(nn), hw(nn), fundo(nn), du(3, nn))
    fundo = real(fh, dp)
    h = max(0.0_dp, real(fprof, dp))
    where (fm == 0_1) h = 0.0_dp
    hu = 0.0_dp; hw = 0.0_dp
    do passo = 1, passos
      vmax = 0.0_dp
      do idx = 1, nn
        if (h(idx) > 1.0e-4_dp) then
          vel = sqrt((hu(idx) / h(idx))**2 + (hw(idx) / h(idx))**2)
          vmax = max(vmax, vel + sqrt(G * h(idx)))
        end if
      end do
      if (vmax <= 0.0_dp) exit
      dt = 0.4_dp * celula / vmax
      ftempo = ftempo + real(dt, c_double)
      ! CFL medido do passo: dt (ax/dx + az/dz) com ax, az limitados
      ! por vmax, teto de 0,8 pela escolha dt = 0,4 celula/vmax.
      fcfl = max(fcfl, real(dt * 2.0_dp * vmax / celula, c_double))
      du = 0.0_dp
      ! Interfaces em x: fluxo F entre i e i+1, com a correcao de
      ! pressao de cada lado entrando na celula correspondente.
      ! Paridade de i: interfaces da mesma paridade escrevem
      ! celulas distintas, paralelismo sem atomic nem corrida.
      do paridade = 0, 1
        !$omp parallel do schedule(static) collapse(2) &
        !$omp& private(i, j) &
        !$omp& if(int(nn, c_int64_t) > 16384_c_int64_t)
        do j = 0, n - 1
          do i = paridade, n - 2, 2
            call interface_x(n, i, j, h, hu, hw, fundo, fm, dt / celula, du)
          end do
        end do
        !$omp end parallel do
      end do
      do paridade = 0, 1
        !$omp parallel do schedule(static) collapse(2) &
        !$omp& private(i, j) &
        !$omp& if(int(nn, c_int64_t) > 16384_c_int64_t)
        do j = paridade, n - 2, 2
          do i = 0, n - 1
            call interface_z(n, i, j, h, hu, hw, fundo, fm, dt / celula, du)
          end do
        end do
        !$omp end parallel do
      end do
      ! Fronteira reflexiva do dominio: fluxo de parede
      ! (0, g h^2/2, 0) em x e (0, 0, g h^2/2) em z, sem o qual a
      ! borda acelera e o lago parado deixa de ser parado.
      do j = 0, n - 1
        idx = j * n + 1
        du(2, idx) = du(2, idx) + dt / celula * G * h(idx)**2 / 2.0_dp
        idx = j * n + n
        du(2, idx) = du(2, idx) - dt / celula * G * h(idx)**2 / 2.0_dp
      end do
      do i = 0, n - 1
        idx = i + 1
        du(3, idx) = du(3, idx) + dt / celula * G * h(idx)**2 / 2.0_dp
        idx = (n - 1) * n + i + 1
        du(3, idx) = du(3, idx) - dt / celula * G * h(idx)**2 / 2.0_dp
      end do
      do idx = 1, nn
        if (fm(idx) == 0_1) then
          h(idx) = 0.0_dp; hu(idx) = 0.0_dp; hw(idx) = 0.0_dp
          cycle
        end if
        h(idx) = max(0.0_dp, h(idx) + du(1, idx))
        hu(idx) = hu(idx) + du(2, idx)
        hw(idx) = hw(idx) + du(3, idx)
        if (h(idx) < 1.0e-4_dp) then
          hu(idx) = 0.0_dp; hw(idx) = 0.0_dp
        else
          ! Manning so freia: divide pelo fator maior que 1.
          vel = sqrt((hu(idx) / h(idx))**2 + (hw(idx) / h(idx))**2)
          vel = 1.0_dp + dt * G * real(fman(idx), dp)**2 * vel / h(idx)**(4.0_dp / 3.0_dp)
          hu(idx) = hu(idx) / vel
          hw(idx) = hw(idx) / vel
          ! Teto de seguranca declarado de 6 m/s: encosta extrema
          ! da fixture nao vira corredeira de 28 m/s.
          vel = sqrt((hu(idx) / h(idx))**2 + (hw(idx) / h(idx))**2)
          if (vel > 6.0_dp) then
            hu(idx) = hu(idx) * 6.0_dp / vel
            hw(idx) = hw(idx) * 6.0_dp / vel
          end if
        end if
      end do
    end do
    fhf = real(h, c_float)
    do idx = 1, nn
      if (h(idx) > 1.0e-4_dp .and. fm(idx) /= 0_1) then
        fvx(idx) = real(hu(idx) / h(idx), c_float)
        fvy(idx) = real(hw(idx) / h(idx), c_float)
      else
        fvx(idx) = 0.0_c_float; fvy(idx) = 0.0_c_float
      end if
    end do
    deallocate(h, hu, hw, fundo, du)
  end subroutine fluxo_agua


  ! Quedas dagua da Ishtar: borda onde o nivel dela cai bruscamente
  ! ao longo do fluxo dela, para agua mais baixa a jusante. Vazao
  ! aproximada da celula Q = max(u.d, 0,15) h celula, em m3/s, com
  ! largura de uma celula, profundidade efetiva teto 3 m.
  ! Limiar de queda max(2 m, 0,25 celula) e montante ate 12 m:
  ! corredeira suave continua superficie animada, degrau vira lamina
  ! e goticulas em quem apresenta. Saida por queda, 10 f32: x, z,
  ! topo, fundo, dirx, dirz, vazao, largura, velocidade, altura.
  subroutine detectar_quedas(n, mundo_m, nivel, profundidade, vx, vy, &
                             saida, max_saida, conta, status)
    integer(c_int), intent(in) :: n, max_saida
    real(c_double), intent(in) :: mundo_m
    type(c_ptr), intent(in) :: nivel, profundidade, vx, vy, saida, conta
    integer(c_int), intent(out) :: status
    real(c_float), pointer :: fniv(:), fprof(:), fvx(:), fvy(:), fout(:)
    integer(c_int), pointer :: fconta
    integer :: i, j, k, nn, d, ni, nj, nk, melhor_d
    integer, parameter :: DI(4) = [1, -1, 0, 0], DJ(4) = [0, 0, 1, -1]
    real(dp) :: celula, limiar, queda, melhor, vel_dir, vazao
    status = 0_c_int
    if (n <= 1 .or. n > 16384 .or. max_saida < 0) then
      status = 1_c_int; return
    end if
    nn = n * n
    call c_f_pointer(nivel, fniv, [int(nn, c_int64_t)])
    call c_f_pointer(profundidade, fprof, [int(nn, c_int64_t)])
    call c_f_pointer(vx, fvx, [int(nn, c_int64_t)])
    call c_f_pointer(vy, fvy, [int(nn, c_int64_t)])
    call c_f_pointer(conta, fconta)
    if (max_saida > 0) call c_f_pointer(saida, fout, &
      [int(10 * max_saida, c_int64_t)])
    fconta = 0_c_int
    celula = mundo_m / real(n - 1, dp)
    limiar = max(2.0_dp, 0.25_dp * celula)
    do j = 0, n - 1
      do i = 0, n - 1
        k = j * n + i + 1
        if (fprof(k) <= 0.08_c_float .or. fprof(k) > 12.0_c_float) cycle
        melhor = 0.0_dp; melhor_d = 0
        do d = 1, 4
          ni = i + DI(d); nj = j + DJ(d)
          if (ni < 0 .or. ni >= n .or. nj < 0 .or. nj >= n) cycle
          nk = nj * n + ni + 1
          if (fprof(nk) <= 0.02_c_float) cycle
          queda = real(fniv(k) - fniv(nk), dp)
          vel_dir = real(fvx(k), dp) * DI(d) + real(fvy(k), dp) * DJ(d)
          if (queda > limiar .and. queda > melhor .and. &
              vel_dir > -0.2_dp) then
            melhor = queda; melhor_d = d
          end if
        end do
        if (melhor_d == 0) cycle
        d = melhor_d
        ni = i + DI(d); nj = j + DJ(d); nk = nj * n + ni + 1
        vel_dir = real(fvx(k), dp) * DI(d) + real(fvy(k), dp) * DJ(d)
        vazao = max(vel_dir, 0.15_dp) * min(real(fprof(k), dp), 3.0_dp) * celula
        fconta = fconta + 1_c_int
        if (fconta <= max_saida) then
          fout((fconta - 1) * 10 + 1) = real((i + 0.5_dp * DI(d)) * celula, c_float)
          fout((fconta - 1) * 10 + 2) = real((j + 0.5_dp * DJ(d)) * celula, c_float)
          fout((fconta - 1) * 10 + 3) = fniv(k)
          fout((fconta - 1) * 10 + 4) = fniv(nk)
          fout((fconta - 1) * 10 + 5) = real(DI(d), c_float)
          fout((fconta - 1) * 10 + 6) = real(DJ(d), c_float)
          fout((fconta - 1) * 10 + 7) = real(vazao, c_float)
          fout((fconta - 1) * 10 + 8) = real(celula, c_float)
          fout((fconta - 1) * 10 + 9) = real(max(vel_dir, 0.15_dp), c_float)
          fout((fconta - 1) * 10 + 10) = real(melhor, c_float)
        end if
      end do
    end do
  end subroutine detectar_quedas

  ! Goticula balistica: p = p0 + v0 t + (0, -g/2, 0) t^2, g = 9,81.
  ! Quem apresenta avalia a mesma equacao no shader por instancia,
  ! sem passo de CPU por quadro; aqui fica a referencia validada.
  pure subroutine goticula_posicao(p0, v0, idade, pos)
    real(dp), intent(in) :: p0(3), v0(3), idade
    real(dp), intent(out) :: pos(3)
    pos = p0 + v0 * idade
    pos(2) = pos(2) - 0.5_dp * 9.81_dp * idade * idade
  end subroutine goticula_posicao

  ! Tempo ate a goticula atingir y_chao, raiz positiva de
  ! y0 + vy t - g t^2/2 = y_chao. Sem queda, devolve zero.
  pure function goticula_impacto(y0, vy, y_chao) result(t)
    real(dp), intent(in) :: y0, vy, y_chao
    real(dp) :: t, disc
    disc = vy * vy + 2.0_dp * 9.81_dp * (y0 - y_chao)
    if (disc <= 0.0_dp .or. y0 <= y_chao) then
      t = 0.0_dp
    else
      t = (vy + sqrt(disc)) / 9.81_dp
    end if
  end function goticula_impacto

  ! Interface em x entre (i,j) e (i+1,j): reconstrucao hidrostatica
  ! com b* = max(bL,bR), Rusanov e correcao g(h^2-h*^2)/2 de cada
  ! lado. Acumula em du com sinais da atualizacao explicita. O
  ! OpenMP escreve celulas distintas por interface em x? Nao: duas
  ! interfaces vizinhas escrevem a mesma celula, entao o laco em x
  ! roda por linhas com cada linha de um fio so, sem corrida.
  subroutine interface_x(n, i, j, h, hu, hw, fundo, fm, dt_dx, du)
    integer, intent(in) :: n, i, j
    real(dp), intent(in) :: h(:), hu(:), hw(:), fundo(:), dt_dx
    integer(1), intent(in) :: fm(:)
    real(dp), intent(inout) :: du(:,:)
    integer :: l, r
    real(dp) :: bl, br, bs, hl, hr, ul, ur, wl, wr, a, f1, f2, f3
    real(dp), parameter :: G = 9.80665_dp
    l = j * n + i + 1; r = l + 1
    if (fm(l) == 0_1 .and. fm(r) == 0_1) return
    bl = fundo(l); br = fundo(r); bs = max(bl, br)
    hl = max(0.0_dp, h(l) + bl - bs)
    hr = max(0.0_dp, h(r) + br - bs)
    ul = 0.0_dp; wl = 0.0_dp; ur = 0.0_dp; wr = 0.0_dp
    if (h(l) > 1.0e-4_dp) then
      ul = hu(l) / h(l); wl = hw(l) / h(l)
    end if
    if (h(r) > 1.0e-4_dp) then
      ur = hu(r) / h(r); wr = hw(r) / h(r)
    end if
    a = max(abs(ul) + sqrt(G * hl), abs(ur) + sqrt(G * hr))
    f1 = 0.5_dp * (hl * ul + hr * ur) - 0.5_dp * a * (hr - hl)
    f2 = 0.5_dp * (hl * ul * ul + G * hl * hl / 2.0_dp + &
                   hr * ur * ur + G * hr * hr / 2.0_dp) &
         - 0.5_dp * a * (hr * ur - hl * ul)
    f3 = 0.5_dp * (hl * ul * wl + hr * ur * wr) &
         - 0.5_dp * a * (hr * wr - hl * wl)
    du(1, l) = du(1, l) - dt_dx * f1
    du(2, l) = du(2, l) - dt_dx * (f2 + G * (h(l)**2 - hl**2) / 2.0_dp)
    du(3, l) = du(3, l) - dt_dx * f3
    du(1, r) = du(1, r) + dt_dx * f1
    du(2, r) = du(2, r) + dt_dx * (f2 + G * (h(r)**2 - hr**2) / 2.0_dp)
    du(3, r) = du(3, r) + dt_dx * f3
  end subroutine interface_x

  subroutine interface_z(n, i, j, h, hu, hw, fundo, fm, dt_dz, du)
    integer, intent(in) :: n, i, j
    real(dp), intent(in) :: h(:), hu(:), hw(:), fundo(:), dt_dz
    integer(1), intent(in) :: fm(:)
    real(dp), intent(inout) :: du(:,:)
    integer :: l, r
    real(dp) :: bl, br, bs, hl, hr, ul, ur, wl, wr, a, g1, g2, g3
    real(dp), parameter :: G = 9.80665_dp
    l = j * n + i + 1; r = l + n
    if (fm(l) == 0_1 .and. fm(r) == 0_1) return
    bl = fundo(l); br = fundo(r); bs = max(bl, br)
    hl = max(0.0_dp, h(l) + bl - bs)
    hr = max(0.0_dp, h(r) + br - bs)
    ul = 0.0_dp; wl = 0.0_dp; ur = 0.0_dp; wr = 0.0_dp
    if (h(l) > 1.0e-4_dp) then
      ul = hu(l) / h(l); wl = hw(l) / h(l)
    end if
    if (h(r) > 1.0e-4_dp) then
      ur = hu(r) / h(r); wr = hw(r) / h(r)
    end if
    a = max(abs(wl) + sqrt(G * hl), abs(wr) + sqrt(G * hr))
    g1 = 0.5_dp * (hl * wl + hr * wr) - 0.5_dp * a * (hr - hl)
    g2 = 0.5_dp * (hl * wl * ul + hr * wr * ur) &
         - 0.5_dp * a * (hr * ur - hl * ul)
    g3 = 0.5_dp * (hl * wl * wl + G * hl * hl / 2.0_dp + &
                   hr * wr * wr + G * hr * hr / 2.0_dp) &
         - 0.5_dp * a * (hr * wr - hl * wl)
    du(1, l) = du(1, l) - dt_dz * g1
    du(2, l) = du(2, l) - dt_dz * g2
    du(3, l) = du(3, l) - dt_dz * (g3 + G * (h(l)**2 - hl**2) / 2.0_dp)
    du(1, r) = du(1, r) + dt_dz * g1
    du(2, r) = du(2, r) + dt_dz * g2
    du(3, r) = du(3, r) + dt_dz * (g3 + G * (h(r)**2 - hr**2) / 2.0_dp)
  end subroutine interface_z

  ! Otica da agua, equacoes do especialista anonimo: Fresnel de
  ! Schlick com F0 = 0,02, Snell com n = 1,333, Beer-Lambert com
  ! kappa RGB em 1/m e termo de raio crepuscular com transmitancias.
  pure function fresnel_agua(cos_theta) result(f)
    real(dp), intent(in) :: cos_theta
    real(dp) :: f
    f = 0.02_dp + 0.98_dp * (1.0_dp - max(0.0_dp, cos_theta))**5
  end function fresnel_agua

  pure subroutine refracao_snell(d, normal, rt)
    real(dp), intent(in) :: d(3), normal(3)
    real(dp), intent(out) :: rt(3)
    real(dp) :: e, c
    e = 1.0_dp / 1.333_dp
    c = -sum(d * normal)
    rt = e * d + (e * c - sqrt(max(0.0_dp, &
         1.0_dp - e * e * (1.0_dp - c * c)))) * normal
  end subroutine refracao_snell

  pure function beer_lambert(kappa, caminho) result(t)
    real(dp), intent(in) :: kappa, caminho
    real(dp) :: t
    t = exp(-kappa * max(0.0_dp, caminho))
  end function beer_lambert

  ! Um passo da soma do raio crepuscular: zero se a nuvem ou a
  ! sombra do terreno zerarem a transmitancia ou a visibilidade.
  pure function passo_raio_crepuscular(t_atm_obs, e_sol, t_atm_sol, &
                                       t_nuvem, vis, beta_rho_fase, ds) result(l)
    real(dp), intent(in) :: t_atm_obs, e_sol, t_atm_sol, t_nuvem
    real(dp), intent(in) :: vis, beta_rho_fase, ds
    real(dp) :: l
    l = t_atm_obs * e_sol * t_atm_sol * t_nuvem * vis * beta_rho_fase * ds
  end function passo_raio_crepuscular

  ! Raios gerais, equacoes de especialista anonimo trazidas por
  ! Mateus em 2026-12-28: p(t) = o + t d, |d| = 1, t > 0,001 m,
  ! acerto e o menor t valido. Cada primitiva devolve t = -1 se
  ! erra. Adaptacao declarada: no EET so terreno e copas de arvore
  ! entram na sombra da regiao visivel, com aceleracao por chunk e
  ! cache por hora; caixa, cilindro e triangulo ficam validados
  ! para casas, postes e malhas quando o mundo tiver objetos.
  pure function raio_plano(o, d, p0, normal) result(t)
    real(dp), intent(in) :: o(3), d(3), p0(3), normal(3)
    real(dp) :: t, denom
    denom = sum(d * normal)
    if (abs(denom) < 1.0e-12_dp) then
      t = -1.0_dp; return
    end if
    t = sum((p0 - o) * normal) / denom
    if (t <= 0.001_dp) t = -1.0_dp
  end function raio_plano

  pure function raio_caixa(o, d, minimo, maximo) result(t)
    real(dp), intent(in) :: o(3), d(3), minimo(3), maximo(3)
    real(dp) :: t, t1, t2, tent, tsai
    integer :: k
    tent = -huge(1.0_dp); tsai = huge(1.0_dp)
    do k = 1, 3
      if (abs(d(k)) < 1.0e-12_dp) then
        if (o(k) < minimo(k) .or. o(k) > maximo(k)) then
          t = -1.0_dp; return
        end if
        cycle
      end if
      t1 = (minimo(k) - o(k)) / d(k)
      t2 = (maximo(k) - o(k)) / d(k)
      tent = max(tent, min(t1, t2))
      tsai = min(tsai, max(t1, t2))
    end do
    if (tsai < max(tent, 0.001_dp)) then
      t = -1.0_dp
    else
      t = max(tent, 0.001_dp)
    end if
  end function raio_caixa

  pure function raio_cilindro(o, d, base, eixo, comprimento, raio) result(t)
    real(dp), intent(in) :: o(3), d(3), base(3), eixo(3)
    real(dp), intent(in) :: comprimento, raio
    real(dp) :: t, m(3), dp_(3), mp(3), a, b, c, disc, s
    m = o - base
    dp_ = d - sum(d * eixo) * eixo
    mp = m - sum(m * eixo) * eixo
    a = sum(dp_ * dp_); b = 2.0_dp * sum(mp * dp_)
    c = sum(mp * mp) - raio * raio
    if (a < 1.0e-12_dp) then
      t = -1.0_dp; return
    end if
    disc = b * b - 4.0_dp * a * c
    if (disc < 0.0_dp) then
      t = -1.0_dp; return
    end if
    t = (-b - sqrt(disc)) / (2.0_dp * a)
    s = sum((m + t * d) * eixo)
    if (t <= 0.001_dp .or. s < 0.0_dp .or. s > comprimento) then
      t = (-b + sqrt(disc)) / (2.0_dp * a)
      s = sum((m + t * d) * eixo)
      if (t <= 0.001_dp .or. s < 0.0_dp .or. s > comprimento) t = -1.0_dp
    end if
  end function raio_cilindro

  ! Esfera: devolve t de entrada e caminho interno, para a
  ! transmitancia da folhagem T = exp(-0,5 DAF caminho).
  pure subroutine raio_esfera(o, d, centro, raio, t, caminho)
    real(dp), intent(in) :: o(3), d(3), centro(3), raio
    real(dp), intent(out) :: t, caminho
    real(dp) :: m(3), b, disc
    m = o - centro
    b = sum(m * d)
    disc = b * b - (sum(m * m) - raio * raio)
    if (disc < 0.0_dp) then
      t = -1.0_dp; caminho = 0.0_dp; return
    end if
    t = -b - sqrt(disc)
    caminho = 2.0_dp * sqrt(disc)
    if (t <= 0.001_dp) then
      ! Origem dentro da copa: caminho e o que resta ate sair.
      caminho = max(0.0_dp, -b + sqrt(disc))
      t = 0.001_dp
      if (caminho <= 0.0_dp) t = -1.0_dp
    end if
  end subroutine raio_esfera

  pure function raio_triangulo(o, d, v0, v1, v2) result(t)
    real(dp), intent(in) :: o(3), d(3), v0(3), v1(3), v2(3)
    real(dp) :: t, e1(3), e2(3), pv(3), s(3), q(3), det, u, v
    e1 = v1 - v0; e2 = v2 - v0
    pv = [d(2) * e2(3) - d(3) * e2(2), &
          d(3) * e2(1) - d(1) * e2(3), &
          d(1) * e2(2) - d(2) * e2(1)]
    det = sum(e1 * pv)
    if (abs(det) < 1.0e-12_dp) then
      t = -1.0_dp; return
    end if
    s = o - v0
    u = sum(s * pv) / det
    q = [s(2) * e1(3) - s(3) * e1(2), &
         s(3) * e1(1) - s(1) * e1(3), &
         s(1) * e1(2) - s(2) * e1(1)]
    v = sum(d * q) / det
    t = sum(e2 * q) / det
    if (u < 0.0_dp .or. v < 0.0_dp .or. u + v > 1.0_dp .or. &
        t <= 0.001_dp) t = -1.0_dp
  end function raio_triangulo

  pure function transmitancia_folha(daf, caminho) result(t)
    real(dp), intent(in) :: daf, caminho
    real(dp) :: t
    t = exp(-0.5_dp * daf * max(0.0_dp, caminho))
  end function transmitancia_folha

  ! Marcha sobre o relevo y = H(x,z) da grade, passo adaptativo
  ! max(minimo, 0,5 delta) e bisseccao ao cruzar. Coordenadas em
  ! metros, x leste, y cima, z sul, grade n por n de lado mundo_m.
  function raio_terreno(o, d, n, mundo_m, height) result(t)
    real(dp), intent(in) :: o(3), d(3), mundo_m
    integer, intent(in) :: n
    real(dp), intent(in) :: height(:)
    real(dp) :: t, celula, delta, t_ant, px, py, pz, meio
    integer :: passo, bissec
    celula = mundo_m / real(n - 1, dp)
    t = 0.001_dp; t_ant = t
    do passo = 1, 4096
      px = o(1) + t * d(1); py = o(2) + t * d(2); pz = o(3) + t * d(3)
      if (px < 0.0_dp .or. pz < 0.0_dp .or. px > mundo_m .or. &
          pz > mundo_m) then
        t = -1.0_dp; return
      end if
      delta = py - bilinear_dp(height, n, px / celula, pz / celula)
      if (delta < 0.0_dp) then
        do bissec = 1, 40
          meio = 0.5_dp * (t_ant + t)
          px = o(1) + meio * d(1); py = o(2) + meio * d(2)
          pz = o(3) + meio * d(3)
          if (py - bilinear_dp(height, n, px / celula, pz / celula) &
              < 0.0_dp) then
            t = meio
          else
            t_ant = meio
          end if
        end do
        t = 0.5_dp * (t_ant + t)
        return
      end if
      t_ant = t
      t = t + max(0.25_dp * celula, 0.5_dp * delta)
      if (t > 4.0_dp * mundo_m) then
        t = -1.0_dp; return
      end if
    end do
    t = -1.0_dp
  end function raio_terreno

  ! Sombra das copas sobre a grade: multiplica a visibilidade que
  ! entra pela transmitancia da folhagem de cada copa esferica que
  ! o raio para o sol atravessa. Arvores em buckets de chunk de
  ! 64 m, cada celula so testa copas dos chunks ao longo do raio
  ! ate a distancia em que a copa mais alta ainda oclui. DAF
  ! declarado de 1,2 por metro. Noite nao muda nada, a visibilidade
  ! ja e zero da sombra do terreno.
  subroutine sombra_copas(n, mundo_m, height, mask, n_arv, arv_x, &
                          arv_y, arv_z, arv_r, sol_elev, sol_azim, &
                          visibilidade, status)
    integer(c_int), intent(in) :: n, n_arv
    real(c_double), intent(in) :: mundo_m
    real(c_float), intent(in) :: sol_elev, sol_azim
    type(c_ptr), intent(in) :: height, mask, arv_x, arv_y, arv_z, arv_r
    type(c_ptr), intent(in) :: visibilidade
    integer(c_int), intent(out) :: status
    real(c_float), pointer :: fh(:), fvis(:), fax(:), fay(:), faz(:), far(:)
    integer(1), pointer :: fm(:)
    integer, allocatable :: conta(:), inicio(:), ordem(:), cursor(:)
    integer :: i, j, idx, k, nb, bx, bz, b, passo, n_passos
    real(dp) :: celula, elev, dir(3), dist_max, altura_max, px, pz
    real(dp) :: o(3), centro(3), t, caminho, trans
    real(dp), parameter :: CHUNK_M = 64.0_dp
    real(dp), parameter :: DAF = 1.2_dp
    status = 0_c_int
    if (n <= 1 .or. n > 16384 .or. n_arv < 0) then
      status = 1_c_int; return
    end if
    elev = real(sol_elev, dp)
    if (elev <= 0.0_dp .or. n_arv == 0) return
    call c_f_pointer(height, fh, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(mask, fm, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(visibilidade, fvis, &
                     [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(arv_x, fax, [int(n_arv, c_int64_t)])
    call c_f_pointer(arv_y, fay, [int(n_arv, c_int64_t)])
    call c_f_pointer(arv_z, faz, [int(n_arv, c_int64_t)])
    call c_f_pointer(arv_r, far, [int(n_arv, c_int64_t)])
    nb = max(1, int(mundo_m / CHUNK_M) + 1)
    allocate(conta(nb * nb), inicio(nb * nb + 1), ordem(n_arv), cursor(nb * nb))
    conta = 0
    altura_max = 0.0_dp
    do k = 1, n_arv
      bx = min(nb - 1, max(0, int(real(fax(k), dp) / CHUNK_M)))
      bz = min(nb - 1, max(0, int(real(faz(k), dp) / CHUNK_M)))
      conta(bz * nb + bx + 1) = conta(bz * nb + bx + 1) + 1
      ! Altura relativa da copa, nao altitude absoluta do terreno.
      altura_max = max(altura_max, 3.0_dp * real(far(k), dp))
    end do
    inicio(1) = 1
    do b = 1, nb * nb
      inicio(b + 1) = inicio(b) + conta(b)
    end do
    cursor = inicio(1:nb * nb)
    do k = 1, n_arv
      bx = min(nb - 1, max(0, int(real(fax(k), dp) / CHUNK_M)))
      bz = min(nb - 1, max(0, int(real(faz(k), dp) / CHUNK_M)))
      b = bz * nb + bx + 1
      ordem(cursor(b)) = k
      cursor(b) = cursor(b) + 1
    end do
    celula = mundo_m / real(n - 1, dp)
    dir = [cos(elev) * cos(real(sol_azim, dp)), sin(elev), &
           cos(elev) * sin(real(sol_azim, dp))]
    dist_max = altura_max / max(0.05_dp, tan(elev)) + CHUNK_M
    n_passos = int(dist_max / CHUNK_M) + 1
    !$omp parallel do schedule(static) collapse(2) &
    !$omp& private(i, j, idx, k, bx, bz, b, passo, px, pz, o, centro, &
    !$omp&         t, caminho, trans) &
    !$omp& if(int(n, c_int64_t) * int(n, c_int64_t) > 16384_c_int64_t)
    do j = 0, n - 1
      do i = 0, n - 1
        idx = j * n + i + 1
        if (fm(idx) == 0_1 .or. fvis(idx) <= 0.001_c_float) cycle
        o = [real(i, dp) * celula, real(fh(idx), dp) + 0.05_dp, &
             real(j, dp) * celula]
        trans = 1.0_dp
        do passo = 0, n_passos
          px = o(1) + dir(1) * real(passo, dp) * CHUNK_M
          pz = o(3) + dir(3) * real(passo, dp) * CHUNK_M
          bx = int(px / CHUNK_M); bz = int(pz / CHUNK_M)
          if (bx < 0 .or. bz < 0 .or. bx >= nb .or. bz >= nb) cycle
          b = bz * nb + bx + 1
          do k = inicio(b), inicio(b + 1) - 1
            centro = [real(fax(ordem(k)), dp), real(fay(ordem(k)), dp), &
                      real(faz(ordem(k)), dp)]
            call raio_esfera(o, dir, centro, real(far(ordem(k)), dp), &
                             t, caminho)
            if (t > 0.0_dp) &
              trans = trans * transmitancia_folha(DAF, caminho)
          end do
          if (trans < 0.01_dp) exit
        end do
        fvis(idx) = real(real(fvis(idx), dp) * trans, c_float)
      end do
    end do
    !$omp end parallel do
    deallocate(conta, inicio, ordem, cursor)
  end subroutine sombra_copas

  ! Feixe bloqueado, correcao do especialista: o mesmo termo em
  ! Esol e no raio crepuscular, Tfeixe = V Vobj Tnuvem. Objeto
  ! opaco com Vobj = 0 zera a direta exatamente; nuvem com tau
  ! finito nunca zera, exp(-tau) positivo.
  pure function transmitancia_feixe(vis_terreno, vis_objeto, t_nuvem) result(t)
    real(dp), intent(in) :: vis_terreno, vis_objeto, t_nuvem
    real(dp) :: t
    t = vis_terreno * vis_objeto * t_nuvem
  end function transmitancia_feixe

  pure function esol_direto(e_sol, t_atm, vis_terreno, vis_objeto, &
                            t_nuvem) result(e)
    real(dp), intent(in) :: e_sol, t_atm, vis_terreno, vis_objeto, t_nuvem
    real(dp) :: e
    e = e_sol * t_atm * transmitancia_feixe(vis_terreno, vis_objeto, t_nuvem)
  end function esol_direto

  pure function transmitancia_nuvem_placa(sigma, caminho_km) result(t)
    real(dp), intent(in) :: sigma, caminho_km
    real(dp) :: t
    t = exp(-sigma * caminho_km)
  end function transmitancia_nuvem_placa

  ! Caustica corrigida: compara a area horizontal do mesmo feixe
  ! no fundo entre superficie plana e ondulada sobre o mesmo
  ! fundo, C = A_plana / A_ondulada, com o raio refratado
  ! intersectando o fundo a profundidade h. O jacobiano do mapa
  ! superficie para fundo sai por diferenca finita no gradiente
  ! da superficie, com a hessiana dada. Superficie plana: C = 1
  ! exatamente. A energia usa N.s/N.y no lugar de N.s.
  pure function caustica_fator(grad_eta, hess_eta, profundidade, sol) result(c)
    real(dp), intent(in) :: grad_eta(2), hess_eta(2,2), profundidade
    real(dp), intent(in) :: sol(3)
    real(dp) :: c, jac_plana, jac_ondulada
    jac_plana = jacobiano_feixe([0.0_dp, 0.0_dp], &
                                reshape([0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp], [2,2]), &
                                profundidade, sol)
    jac_ondulada = jacobiano_feixe(grad_eta, hess_eta, profundidade, sol)
    if (abs(jac_ondulada) < 1.0e-12_dp) then
      c = 1.0_dp
    else
      c = abs(jac_plana) / abs(jac_ondulada)
    end if
  end function caustica_fator

  pure function jacobiano_feixe(grad_eta, hess_eta, profundidade, sol) result(det)
    real(dp), intent(in) :: grad_eta(2), hess_eta(2,2), profundidade
    real(dp), intent(in) :: sol(3)
    real(dp) :: det, eps, mapa_p(2), mapa_m(2), jac(2,2)
    integer :: k
    eps = 1.0e-4_dp
    do k = 1, 2
      mapa_p = mapa_fundo(grad_eta + eps * hess_eta(:,k), profundidade, sol) &
               + eps * [merge(1.0_dp, 0.0_dp, k == 1), &
                        merge(1.0_dp, 0.0_dp, k == 2)]
      mapa_m = mapa_fundo(grad_eta - eps * hess_eta(:,k), profundidade, sol) &
               - eps * [merge(1.0_dp, 0.0_dp, k == 1), &
                        merge(1.0_dp, 0.0_dp, k == 2)]
      jac(:,k) = (mapa_p - mapa_m) / (2.0_dp * eps)
    end do
    det = jac(1,1) * jac(2,2) - jac(1,2) * jac(2,1)
  end function jacobiano_feixe

  ! Deslocamento horizontal do raio do sol refratado na superficie
  ! de gradiente dado ate o fundo a profundidade h.
  pure function mapa_fundo(grad_eta, profundidade, sol) result(desloc)
    real(dp), intent(in) :: grad_eta(2), profundidade, sol(3)
    real(dp) :: desloc(2), normal(3), d(3), rt(3), inv
    inv = 1.0_dp / sqrt(grad_eta(1)**2 + 1.0_dp + grad_eta(2)**2)
    normal = [-grad_eta(1) * inv, inv, -grad_eta(2) * inv]
    d = -sol
    call refracao_snell(d, normal, rt)
    desloc = rt([1,3]) * profundidade / max(abs(rt(2)), 1.0e-6_dp)
  end function mapa_fundo

end module ishtar_nucleo

function ishtar_versao() bind(C, name="ishtar_versao") result(v)
  use, intrinsic :: iso_c_binding, only: c_int
  integer(c_int) :: v
  v = 3_c_int
end function ishtar_versao

! Retorna 0 em sucesso, 1 dimensao invalida, 2 tipo desconhecido,
! 3 genero de nuvem desconhecido. genero 0 e sem nuvem, 1 a 10 sao
! os generos da tabela, na ordem documentada no nucleo.
function ishtar_gerar_nuvem(tipo, semente, largura, altura_px, tempo, &
                            sol_elev, sol_azim, genero, saida) &
    bind(C, name="ishtar_gerar_nuvem") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_int64_t, c_float, c_ptr
  use ishtar_nucleo, only: gerar
  integer(c_int), value :: tipo, largura, altura_px, genero
  integer(c_int64_t), value :: semente
  real(c_float), value :: tempo, sol_elev, sol_azim
  type(c_ptr), value :: saida
  integer(c_int) :: status
  call gerar(tipo, semente, largura, altura_px, tempo, sol_elev, &
             sol_azim, genero, saida, status)
end function ishtar_gerar_nuvem

! Compatibilidade com a ABI anterior: cumulus, genero 9.
function ishtar_gerar(tipo, semente, largura, altura_px, tempo, sol_elev, sol_azim, saida) &
    bind(C, name="ishtar_gerar") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_int64_t, c_float, c_ptr
  use ishtar_nucleo, only: gerar
  integer(c_int), value :: tipo, largura, altura_px
  integer(c_int64_t), value :: semente
  real(c_float), value :: tempo, sol_elev, sol_azim
  type(c_ptr), value :: saida
  integer(c_int) :: status
  call gerar(tipo, semente, largura, altura_px, tempo, sol_elev, &
             sol_azim, 9_c_int, saida, status)
end function ishtar_gerar

! Campos do Enki sem o campo water: n, mundo e mar em metros, quatro
! campos f32 n*n e mask u8 n*n, linha a linha j*n+i. iluminar 0 ou 1.
function ishtar_gerar_campos(n, mundo_m, mar_m, height, river, temp, humid, &
                             mask, iluminar, sol_elev, sol_azim, saida) &
    bind(C, name="ishtar_gerar_campos") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_float, c_double, c_ptr
  use ishtar_nucleo, only: gerar_campos
  integer(c_int), value :: n, iluminar
  real(c_double), value :: mundo_m, mar_m
  real(c_float), value :: sol_elev, sol_azim
  type(c_ptr), value :: height, river, temp, humid, mask, saida
  integer(c_int) :: status
  call gerar_campos(n, mundo_m, mar_m, height, river, temp, humid, &
                    mask, iluminar, sol_elev, sol_azim, saida, status)
end function ishtar_gerar_campos

! Tipo iluminado somando sois: elevs, azims e intensidades f32
! por sol, cores f32 RGB por sol, visibilidades f32 n_sois*n*n
! com Vk de cada sol por celula.
function ishtar_gerar_campos_sois(n, mundo_m, mar_m, height, river, &
    temp, humid, mask, n_sois, elevs, azims, intensidades, cores, &
    visibilidades, saida) bind(C, name="ishtar_gerar_campos_sois") &
    result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr
  use ishtar_nucleo, only: gerar_campos_sois
  integer(c_int), value :: n, n_sois
  real(c_double), value :: mundo_m, mar_m
  type(c_ptr), value :: height, river, temp, humid, mask, saida
  type(c_ptr), value :: elevs, azims, intensidades, cores, visibilidades
  integer(c_int) :: status
  call gerar_campos_sois(n, mundo_m, mar_m, height, river, temp, &
                         humid, mask, n_sois, elevs, azims, &
                         intensidades, cores, visibilidades, saida, &
                         status)
end function ishtar_gerar_campos_sois

! Vk do observador por sol, f64[4], para o raio crepuscular.
function ishtar_definir_visibilidade_sois(vk) &
    bind(C, name="ishtar_definir_visibilidade_sois") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr, &
       c_f_pointer
  use ishtar_nucleo, only: definir_visibilidade_sois, dp
  type(c_ptr), value :: vk
  integer(c_int) :: status
  real(c_double), pointer :: fv(:)
  call c_f_pointer(vk, fv, [4])
  call definir_visibilidade_sois(real(fv, dp))
  status = 0_c_int
end function ishtar_definir_visibilidade_sois

! Superficie de agua da Ishtar: nivel e profundidade f32 n*n, sem
! receber o campo water do Enki.
function ishtar_superficie_agua(n, mundo_m, mar_m, height, river, mask, &
                                nivel, profundidade) &
    bind(C, name="ishtar_superficie_agua") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr
  use ishtar_nucleo, only: superficie_agua
  integer(c_int), value :: n
  real(c_double), value :: mundo_m, mar_m
  type(c_ptr), value :: height, river, mask, nivel, profundidade
  integer(c_int) :: status
  call superficie_agua(n, mundo_m, mar_m, height, river, mask, &
                       nivel, profundidade, status)
end function ishtar_superficie_agua

function ishtar_gerar_normal_agua(semente, largura, altura_px, tempo, saida) &
    bind(C, name="ishtar_gerar_normal_agua") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_int64_t, c_float, c_ptr
  use ishtar_nucleo, only: gerar_normal_agua
  integer(c_int64_t), value :: semente
  integer(c_int), value :: largura, altura_px
  real(c_float), value :: tempo
  type(c_ptr), value :: saida
  integer(c_int) :: status
  call gerar_normal_agua(semente, largura, altura_px, tempo, saida, status)
end function ishtar_gerar_normal_agua

function ishtar_sol_posicao(hora, lat_graus, decl_graus, elev, azim) &
    bind(C, name="ishtar_sol_posicao") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr, c_f_pointer
  use ishtar_nucleo, only: sol_posicao, dp
  real(c_double), value :: hora, lat_graus, decl_graus
  type(c_ptr), value :: elev, azim
  integer(c_int) :: status
  real(c_double), pointer :: fe, fa
  real(dp) :: e, a
  call sol_posicao(real(hora, dp), real(lat_graus, dp), &
                   real(decl_graus, dp), e, a)
  call c_f_pointer(elev, fe)
  call c_f_pointer(azim, fa)
  fe = real(e, c_double); fa = real(a, c_double)
  status = 0_c_int
end function ishtar_sol_posicao

function ishtar_sombra_solar(n, mundo_m, height, mask, sol_elev, &
                             sol_azim, visibilidade) &
    bind(C, name="ishtar_sombra_solar") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_float, c_double, c_ptr
  use ishtar_nucleo, only: sombra_solar
  integer(c_int), value :: n
  real(c_double), value :: mundo_m
  real(c_float), value :: sol_elev, sol_azim
  type(c_ptr), value :: height, mask, visibilidade
  integer(c_int) :: status
  call sombra_solar(n, mundo_m, height, mask, sol_elev, sol_azim, &
                    visibilidade, status)
end function ishtar_sombra_solar

function ishtar_fluxo_agua(n, mundo_m, height, river, mask, nivel, &
                           profundidade, manning, passos, vx, vy, &
                           h_final, tempo_simulado, cfl_max) &
    bind(C, name="ishtar_fluxo_agua") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr
  use ishtar_nucleo, only: fluxo_agua
  integer(c_int), value :: n, passos
  real(c_double), value :: mundo_m
  type(c_ptr), value :: height, river, mask, nivel, profundidade
  type(c_ptr), value :: manning, vx, vy, h_final, tempo_simulado, cfl_max
  integer(c_int) :: status
  call fluxo_agua(n, mundo_m, height, river, mask, nivel, &
                  profundidade, manning, passos, vx, vy, &
                  h_final, tempo_simulado, cfl_max, status)
end function ishtar_fluxo_agua

function ishtar_sombra_copas(n, mundo_m, height, mask, n_arv, arv_x, &
                             arv_y, arv_z, arv_r, sol_elev, sol_azim, &
                             visibilidade) &
    bind(C, name="ishtar_sombra_copas") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_float, c_double, c_ptr
  use ishtar_nucleo, only: sombra_copas
  integer(c_int), value :: n, n_arv
  real(c_double), value :: mundo_m
  real(c_float), value :: sol_elev, sol_azim
  type(c_ptr), value :: height, mask, arv_x, arv_y, arv_z, arv_r
  type(c_ptr), value :: visibilidade
  integer(c_int) :: status
  call sombra_copas(n, mundo_m, height, mask, n_arv, arv_x, arv_y, &
                    arv_z, arv_r, sol_elev, sol_azim, visibilidade, status)
end function ishtar_sombra_copas

function ishtar_sol_posicao_dia(hora, lat_graus, dia, longitude, &
                                long_fuso, hora_relogio, elev, azim) &
    bind(C, name="ishtar_sol_posicao_dia") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr, c_f_pointer
  use ishtar_nucleo, only: sol_posicao_dia, dp
  real(c_double), value :: hora, lat_graus, longitude, long_fuso
  integer(c_int), value :: dia, hora_relogio
  type(c_ptr), value :: elev, azim
  integer(c_int) :: status
  real(c_double), pointer :: fe, fa
  real(dp) :: e, a
  call sol_posicao_dia(real(hora, dp), real(lat_graus, dp), int(dia), &
                       real(longitude, dp), real(long_fuso, dp), &
                       int(hora_relogio), e, a)
  call c_f_pointer(elev, fe)
  call c_f_pointer(azim, fa)
  fe = real(e, c_double); fa = real(a, c_double)
  status = 0_c_int
end function ishtar_sol_posicao_dia

function ishtar_detectar_quedas(n, mundo_m, nivel, profundidade, vx, vy, &
                                saida, max_saida, conta) &
    bind(C, name="ishtar_detectar_quedas") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr
  use ishtar_nucleo, only: detectar_quedas
  integer(c_int), value :: n, max_saida
  real(c_double), value :: mundo_m
  type(c_ptr), value :: nivel, profundidade, vx, vy, saida, conta
  integer(c_int) :: status
  call detectar_quedas(n, mundo_m, nivel, profundidade, vx, vy, &
                       saida, max_saida, conta, status)
end function ishtar_detectar_quedas

! Tempo atmosferico: parametros em f64, vento por camada baixa,
! media e alta em m/s, dt simulado em s, reiniciar 0 ou 1.
! Coberturas atuais dos 10 generos saem em coberturas, f64[10].
function ishtar_tempo_atm(t_c, ur_b, ur_m, ur_a, gama_b, gama_m, &
    gama_a, cape, subida, inversao, vb_x, vb_z, vm_x, vm_z, &
    va_x, va_z, elev_sol, dt, reiniciar, coberturas) &
    bind(C, name="ishtar_tempo_atm") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr, c_f_pointer
  use ishtar_nucleo, only: definir_tempo_atm, cobertura_estado, dp
  real(c_double), value :: t_c, ur_b, ur_m, ur_a, gama_b, gama_m
  real(c_double), value :: gama_a, cape, subida, elev_sol, dt
  real(c_double), value :: vb_x, vb_z, vm_x, vm_z, va_x, va_z
  integer(c_int), value :: inversao, reiniciar
  type(c_ptr), value :: coberturas
  integer(c_int) :: status
  real(c_double), pointer :: fc(:)
  integer :: g
  call definir_tempo_atm(real(t_c, dp), real(ur_b, dp), real(ur_m, dp), &
    real(ur_a, dp), real(gama_b, dp), real(gama_m, dp), real(gama_a, dp), &
    real(cape, dp), real(subida, dp), inversao /= 0_c_int, &
    [real(vb_x, dp), real(vb_z, dp)], [real(vm_x, dp), real(vm_z, dp)], &
    [real(va_x, dp), real(va_z, dp)], real(elev_sol, dp), &
    real(dt, dp), reiniciar /= 0_c_int)
  call c_f_pointer(coberturas, fc, [10])
  do g = 1, 10
    fc(g) = real(cobertura_estado(g), c_double)
  end do
  status = 0_c_int
end function ishtar_tempo_atm

! Astronomia: vetor f64 achatado layout versao 1, documentado no
! Rust em Astronomia. Retorna 0 em sucesso, 1 vetor curto e 2
! parametro fora da faixa.
function ishtar_astronomia_definir(params, n_params) &
    bind(C, name="ishtar_astronomia_definir") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr, c_f_pointer
  use ishtar_nucleo, only: definir_astronomia, dp
  type(c_ptr), value :: params
  integer(c_int), value :: n_params
  integer(c_int) :: status
  real(c_double), pointer :: fp(:)
  integer :: st
  call c_f_pointer(params, fp, [int(n_params)])
  call definir_astronomia(real(fp, dp), int(n_params), st)
  status = int(st, c_int)
end function ishtar_astronomia_definir

function ishtar_astronomia_limpar() &
    bind(C, name="ishtar_astronomia_limpar") result(status)
  use, intrinsic :: iso_c_binding, only: c_int
  use ishtar_nucleo, only: limpar_astronomia
  integer(c_int) :: status
  call limpar_astronomia()
  status = 0_c_int
end function ishtar_astronomia_limpar

! Estado dos corpos em f64 achatado, layout documentado no Rust.
! Devolve quantos valores escreveu, 0 sem astronomia definida.
function ishtar_astronomia_estado(saida, max_saida) &
    bind(C, name="ishtar_astronomia_estado") result(conta)
  use, intrinsic :: iso_c_binding, only: c_int, c_double, c_ptr, c_f_pointer
  use ishtar_nucleo, only: estado_astronomia, dp
  type(c_ptr), value :: saida
  integer(c_int), value :: max_saida
  integer(c_int) :: conta
  real(c_double), pointer :: fs(:)
  real(dp), allocatable :: bruto(:)
  integer :: n
  allocate(bruto(max(1, int(max_saida))))
  call estado_astronomia(bruto, int(max_saida), n)
  if (n > 0) then
    call c_f_pointer(saida, fs, [n])
    fs = real(bruto(1:n), c_double)
  end if
  deallocate(bruto)
  conta = int(n, c_int)
end function ishtar_astronomia_estado

! Acertos e faltas do cache do panorama inercial do fundo.
function ishtar_astronomia_cache(acertos, faltas) &
    bind(C, name="ishtar_astronomia_cache") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_ptr, c_f_pointer
  use ishtar_nucleo, only: cache_panorama_astros
  type(c_ptr), value :: acertos, faltas
  integer(c_int) :: status
  integer(c_int), pointer :: fa, ff
  integer :: a, f
  call cache_panorama_astros(a, f)
  call c_f_pointer(acertos, fa)
  call c_f_pointer(faltas, ff)
  fa = int(a, c_int); ff = int(f, c_int)
  status = 0_c_int
end function ishtar_astronomia_cache

! Textura de material: cor e normal RGBA8, tile periodico.
function ishtar_gerar_material(material, semente, largura, altura_px, &
                               escala_m, saida_cor, saida_normal) &
    bind(C, name="ishtar_gerar_material") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_int64_t, c_float, c_ptr
  use ishtar_nucleo, only: gerar_material
  integer(c_int), value :: material, largura, altura_px
  integer(c_int64_t), value :: semente
  real(c_float), value :: escala_m
  type(c_ptr), value :: saida_cor, saida_normal
  integer(c_int) :: status
  call gerar_material(material, semente, largura, altura_px, escala_m, &
                      saida_cor, saida_normal, status)
end function ishtar_gerar_material

! Limite de nucleos OpenMP, devolve o aplicado.
function ishtar_definir_nucleos(n) bind(C, name="ishtar_definir_nucleos") &
    result(aplicado)
  use, intrinsic :: iso_c_binding, only: c_int
  use ishtar_nucleo, only: definir_nucleos
  integer(c_int), value :: n
  integer(c_int) :: aplicado
  integer :: a
  call definir_nucleos(int(n), a)
  aplicado = int(a, c_int)
end function ishtar_definir_nucleos

function ishtar_nucleos_atual() bind(C, name="ishtar_nucleos_atual") &
    result(n)
  use, intrinsic :: iso_c_binding, only: c_int
  use ishtar_nucleo, only: nucleos_atual
  integer(c_int) :: n
  n = int(nucleos_atual(), c_int)
end function ishtar_nucleos_atual

! Tetos do perfil de hardware: panorama, vagas e estrelas.
function ishtar_definir_limites(pano_w, pano_vagas, estrelas) &
    bind(C, name="ishtar_definir_limites") result(status)
  use, intrinsic :: iso_c_binding, only: c_int
  use ishtar_nucleo, only: definir_limites
  integer(c_int), value :: pano_w, pano_vagas, estrelas
  integer(c_int) :: status
  call definir_limites(int(pano_w), int(pano_vagas), int(estrelas))
  status = 0_c_int
end function ishtar_definir_limites
