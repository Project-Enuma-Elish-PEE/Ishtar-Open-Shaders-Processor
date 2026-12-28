! Ishtar Open Shaders-Processor, iteracao 2 cientifica.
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
! - Ceu: espalhamento Rayleigh e Mie de espalhamento simples, coeficientes
!   e alturas de escala de Bruneton e Neyret 2008 e Hillaire 2020,
!   massa de ar de Kasten e Young 1989, fase Cornette e Shanks.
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
       c_ptr, c_f_pointer
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none
  private
  public :: gerar, gerar_campos
  public :: fase_rayleigh, fase_mie, massa_de_ar, dispersao_omega
  public :: fresnel_schlick, f0_agua, ruido_grad, fbm_grad, altura_grad
  public :: agua_campo, ceu_radiancia, brdf_lambert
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
  ! Coeficientes de espalhamento Rayleigh ao nivel do mar, 1/m, canais
  ! 680, 550 e 440 nm. Bruneton e Neyret 2008, Hillaire 2020.
  real(dp), parameter :: BETA_R(3) = [5.802e-6_dp, 13.558e-6_dp, 33.100e-6_dp]
  ! Mie: espalhamento e extincao ao nivel do mar, 1/m, Hillaire 2020.
  real(dp), parameter :: BETA_M_ESP = 3.996e-6_dp
  real(dp), parameter :: BETA_M_EXT = 4.440e-6_dp
  real(dp), parameter :: ALTURA_R = 8000.0_dp   ! m, escala Rayleigh
  real(dp), parameter :: ALTURA_M = 1200.0_dp   ! m, escala Mie
  real(dp), parameter :: G_MIE = 0.8_dp         ! assimetria Cornette-Shanks
  ! Dominio fisico da textura de agua e profundidade, escolha artistica.
  real(dp), parameter :: AGUA_LADO_M = 64.0_dp
  real(dp), parameter :: AGUA_PROF_M = 20.0_dp
  integer, parameter, public :: N_ONDAS = 20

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

  pure subroutine misturar(r, g, b, r2, g2, b2, t)
    real(dp), intent(inout) :: r, g, b
    real(dp), intent(in) :: r2, g2, b2, t
    real(dp) :: tt
    tt = limitar(t)
    r = r + (r2 - r) * tt; g = g + (g2 - g) * tt; b = b + (b2 - b) * tt
  end subroutine misturar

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

  ! Radiancia do ceu por espalhamento simples, forma fechada com massa
  ! de ar para o caminho do sol e da vista. Aproximacao declarada:
  ! atmosfera plano-paralela com densidade exponencial integrada pela
  ! massa de ar, sem espalhamento multiplo e sem ozonio.
  ! Entrada: cossenos de zenite da vista e do sol e cosseno do angulo
  ! de espalhamento. Saida: radiancia linear por canal, irradiancia
  ! solar no topo normalizada em 1 por canal.
  pure subroutine ceu_radiancia(cos_vista, cos_sol, mu, rad)
    real(dp), intent(in) :: cos_vista, cos_sol, mu
    real(dp), intent(out) :: rad(3)
    real(dp) :: am_vista, am_sol
    am_vista = massa_de_ar(acos(max(-1.0_dp, min(1.0_dp, cos_vista))))
    am_sol = massa_de_ar(acos(max(-1.0_dp, min(1.0_dp, cos_sol))))
    call ceu_radiancia_am(am_vista, am_sol, mu, rad)
  end subroutine ceu_radiancia

  pure subroutine ceu_radiancia_am(am_vista, am_sol, mu, rad)
    real(dp), intent(in) :: am_vista, am_sol, mu
    real(dp), intent(out) :: rad(3)
    real(dp) :: tau_vista(3), tau_sol(3), tau_total(3)
    real(dp) :: fonte(3), pr, pm
    integer :: c
    pr = fase_rayleigh(mu)
    pm = fase_mie(mu, G_MIE)
    do c = 1, 3
      tau_vista(c) = (BETA_R(c) * ALTURA_R + BETA_M_EXT * ALTURA_M) * am_vista
      tau_sol(c) = (BETA_R(c) * ALTURA_R + BETA_M_EXT * ALTURA_M) * am_sol
      tau_total(c) = tau_vista(c) + tau_sol(c)
      ! Fracao espalhada por canal, ponderada pelas colunas opticas.
      fonte(c) = (BETA_R(c) * ALTURA_R * pr + BETA_M_ESP * ALTURA_M * pm) / &
                 (BETA_R(c) * ALTURA_R + BETA_M_EXT * ALTURA_M)
      ! Integral fechada do espalhamento simples ao longo da vista com
      ! atenuacao do sol aproximada pela massa de ar no ponto medio.
      rad(c) = fonte(c) * (1.0_dp - exp(-tau_total(c))) * &
               exp(-0.5_dp * tau_sol(c))
    end do
  end subroutine ceu_radiancia_am

  ! Relacao de dispersao de ondas de gravidade em profundidade h.
  pure function dispersao_omega(k, profundidade) result(omega)
    real(dp), intent(in) :: k, profundidade
    real(dp) :: omega
    omega = sqrt(GRAVIDADE * k * tanh(k * profundidade))
  end function dispersao_omega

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
    ! Exposicao e gama de exibicao: escolha artistica declarada.
    r = limitar((1.0_dp - exp(-max(0.0_dp, v) * 14.0_dp))**(1.0_dp / 2.2_dp))
  end function tom

  subroutine gerar(tipo, semente, largura, altura_px, tempo, sol_elev, sol_azim, saida, status)
    integer(c_int), intent(in) :: tipo, largura, altura_px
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
    real(dp) :: am_sol, ceu_ref(3)
    real(dp), allocatable :: fator_ceu(:, :)

    status = 0_c_int
    if (largura <= 0 .or. altura_px <= 0) then
      status = 1_c_int; return
    end if
    if (tipo < 1_c_int .or. tipo > 4_c_int) then
      status = 2_c_int; return
    end if
    call c_f_pointer(saida, px, [int(largura, c_int64_t) * int(altura_px, c_int64_t) * 4_c_int64_t])
    t_s = real(tempo, dp); elev_s = real(sol_elev, dp); azim_s = real(sol_azim, dp)
    lx = cos(elev_s) * cos(azim_s)
    ly = cos(elev_s) * sin(azim_s)
    lz = sin(elev_s)
    am_sol = massa_de_ar(max(0.0_dp, PI / 2.0_dp - elev_s))
    call preparar_ondas(semente, comp_m, comp_n, comp_amp, comp_fase, &
                        comp_omega, comp_kx, comp_ky)
    call ceu_radiancia(1.0_dp, lz, lz, ceu_ref)
    ceu_ref = [tom(ceu_ref(1)), tom(ceu_ref(2)), tom(ceu_ref(3))]
    ! Fator de atenuacao do ceu por linha: a massa de ar da vista so
    ! depende da elevacao da linha, entao o exponencial sai do pixel.
    allocate(fator_ceu(3, altura_px))
    block
      integer :: yy, cc
      real(dp) :: am_v, tau_v, tau_s
      do yy = 0, altura_px - 1
        am_v = massa_de_ar(max(0.0_dp, PI / 2.0_dp - &
                 (1.15_dp - 1.50_dp * real(yy, dp) / real(altura_px, dp))))
        do cc = 1, 3
          tau_v = (BETA_R(cc) * ALTURA_R + BETA_M_EXT * ALTURA_M) * am_v
          tau_s = (BETA_R(cc) * ALTURA_R + BETA_M_EXT * ALTURA_M) * am_sol
          fator_ceu(cc, yy + 1) = (1.0_dp - exp(-(tau_v + tau_s))) * exp(-0.5_dp * tau_s)
        end do
      end do
    end block

    !$omp parallel do schedule(static) collapse(2) &
    !$omp& private(x, y, u, v, r, g, b, i) &
    !$omp& if(int(largura, c_int64_t) * int(altura_px, c_int64_t) > 16384_c_int64_t)
    do y = 0, altura_px - 1
      do x = 0, largura - 1
        v = real(y, dp) / real(altura_px, dp)
        u = real(x, dp) / real(largura, dp)
        select case (tipo)
        case (TIPO_CEU)
          call pixel_ceu(u, v, t_s, elev_s, azim_s, fator_ceu(:, y + 1), semente, r, g, b)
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
        px(i + 1) = int(limitar(r) * 255.0_dp, 1)
        px(i + 2) = int(limitar(g) * 255.0_dp, 1)
        px(i + 3) = int(limitar(b) * 255.0_dp, 1)
        px(i + 4) = int(-1, 1)
      end do
    end do
    !$omp end parallel do
  end subroutine gerar

  pure subroutine pixel_ceu(u, v, tempo, elev_s, azim_s, fator, semente, r, g, b)
    real(dp), intent(in) :: u, v, tempo, elev_s, azim_s, fator(3)
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: r, g, b
    real(dp) :: azim_v, elev_v, vx, vy, vz, sx, sy, sz, mu, rad(3)
    real(dp) :: nuvem, lixo1, lixo2, disco
    ! Panorama: azimute fecha em 2pi, elevacao da vista de -0,35 a 1,15 rad.
    azim_v = (u - 0.5_dp) * 2.0_dp * PI
    elev_v = 1.15_dp - 1.50_dp * v
    vx = cos(elev_v) * cos(azim_v); vy = cos(elev_v) * sin(azim_v); vz = sin(elev_v)
    sx = cos(elev_s) * cos(azim_s); sy = cos(elev_s) * sin(azim_s); sz = sin(elev_s)
    mu = max(-1.0_dp, min(1.0_dp, vx * sx + vy * sy + vz * sz))
    block
      real(dp) :: pr, pm
      integer :: cc
      pr = fase_rayleigh(mu); pm = fase_mie(mu, G_MIE)
      do cc = 1, 3
        rad(cc) = (BETA_R(cc) * ALTURA_R * pr + BETA_M_ESP * ALTURA_M * pm) / &
                  (BETA_R(cc) * ALTURA_R + BETA_M_EXT * ALTURA_M) * fator(cc)
      end do
    end block
    r = tom(rad(1) * 1.35_dp); g = tom(rad(2)); b = tom(rad(3) * 0.85_dp)
    ! Disco solar: raio angular medio do Sol, 0,00465 rad, com borda suave.
    disco = smoothstep_dp(0.999989_dp, 0.999996_dp, mu)
    r = r + disco * 0.9_dp; g = g + disco * 0.85_dp; b = b + disco * 0.7_dp
    ! Nuvem fBm artistica sobre o ceu fisico.
    call fbm_grad(u + tempo * 0.01_dp, v * 0.5_dp, 6_c_int64_t, &
                  semente, 41_c_int64_t, 5, nuvem, lixo1, lixo2)
    nuvem = max(0.0_dp, (nuvem - 0.52_dp) * 2.6_dp)
    nuvem = nuvem * (0.35_dp + 0.65_dp * v)
    call misturar(r, g, b, 1.0_dp, 0.98_dp, 0.96_dp, min(0.9_dp, nuvem))
  end subroutine pixel_ceu

  pure function smoothstep_dp(a, b, x) result(s)
    real(dp), intent(in) :: a, b, x
    real(dp) :: s, t
    t = max(0.0_dp, min(1.0_dp, (x - a) / (b - a)))
    s = suave(t)
  end function smoothstep_dp

  pure subroutine pixel_agua(u, v, tempo, lx, ly, lz, semente, comp_m, comp_n, &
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
    call agua_campo_comp(u, v, tempo, comp_m, comp_n, comp_amp, comp_fase, &
                         comp_omega, comp_kx, comp_ky, h_m, dhdx, dhdy)
    ! Detalhe capilar artistico com gradiente analitico, escala pequena.
    call fbm_grad(u + tempo * 0.02_dp, v, 24_c_int64_t, &
                  semente, 53_c_int64_t, 4, detalhe, d1, d2)
    dhdx = dhdx + d1 * 0.012_dp / 64.0_dp
    dhdy = dhdy + d2 * 0.012_dp / 64.0_dp
    inv = 1.0_dp / sqrt(dhdx * dhdx + dhdy * dhdy + 1.0_dp)
    nx = -dhdx * inv; ny = -dhdy * inv; nz = inv
    ndotl = max(0.0_dp, nx * lx + ny * ly + nz * lz)
    ! Vista quase vertical sobre o tile, escolha declarada.
    ndotv = nz
    fres = fresnel_schlick(ndotv, f0_agua())
    ! Meio vetor vista e sol para o GGX.
    hx = lx; hy = ly; hz = lz + 1.0_dp
    inv = 1.0_dp / sqrt(hx * hx + hy * hy + hz * hz)
    hx = hx * inv; hy = hy * inv; hz = hz * inv
    ndoth = max(0.0_dp, nx * hx + ny * hy + nz * hz)
    espec = ggx_d(ndoth, 0.12_dp) * fresnel_schlick(max(0.0_dp, hx * lx + hy * ly + hz * lz), f0_agua()) &
            / max(1.0e-6_dp, 4.0_dp * ndotv) * ndotl
    ! Reflexo do ceu fisico precomputado uma vez por geracao no zenite.
    r = 0.05_dp + fres * ceu_ref_tom(1) * 6.0_dp + espec * 1.6_dp
    g = 0.30_dp + fres * ceu_ref_tom(2) * 6.0_dp + espec * 1.5_dp
    b = 0.48_dp + fres * ceu_ref_tom(3) * 6.0_dp + espec * 1.2_dp
    r = r * (0.55_dp + 0.45_dp * ndotl)
    g = g * (0.55_dp + 0.45_dp * ndotl)
    b = b * (0.55_dp + 0.45_dp * ndotl)
    espuma = max(0.0_dp, (h_m - 0.30_dp) * 1.8_dp) * detalhe
    r = r + espuma * 0.5_dp; g = g + espuma * 0.55_dp; b = b + espuma * 0.5_dp
  end subroutine pixel_agua

  pure subroutine pixel_iluminacao(u, v, lx, ly, lz, semente, r, g, b)
    real(dp), intent(in) :: u, v, lx, ly, lz
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: r, g, b
    real(dp) :: h, dhdu, dhdv, nx, ny, nz, inv, ndotl, escala
    ! Relevo artistico: gradiente do campo escalado para normal.
    real(dp), parameter :: RELEVO = 0.55_dp
    call cor_do_tipo(u, v, semente, r, g, b, h, dhdu, dhdv)
    inv = 1.0_dp / sqrt((RELEVO * dhdu)**2 + (RELEVO * dhdv)**2 + 1.0_dp)
    nx = -RELEVO * dhdu * inv; ny = -RELEVO * dhdv * inv; nz = inv
    ndotl = max(0.0_dp, nx * lx + ny * ly + nz * lz)
    ! Lambert: saida = albedo/pi * irradiancia * ndotl, mais ambiente
    ! hemisferico artistico. O fator pi da exposicao cancela o /pi e
    ! fica declarado; a conservacao vale para a BRDF, ver validacao.
    escala = 0.30_dp + PI * brdf_lambert(1.0_dp) * ndotl * max(0.0_dp, lz + 0.25_dp)
    r = r * escala; g = g * escala; b = b * escala
  end subroutine pixel_iluminacao

  ! Classificacao e iluminacao a partir dos campos reais do Enki.
  ! Contrato lido em Enki-Open-WorldGenerator, src/terrain/mod.rs:
  ! World { n, world (m), sea (m), height Vec<f32> (m),
  ! water Vec<f32> (nivel da superficie de agua, m),
  ! river Vec<f32> (0..1), temp Vec<f32> (0..1), humid Vec<f32> (0..1),
  ! color, mask Vec<u8> }. Indice j*n+i, celula world/(n-1).
  ! Aqui os campos entram como f32 por ponteiro, sem copiar o World.
  ! Inclinação por diferenca central na grade, em m/m, mesmo metodo do
  ! World::grad do Enki. Limiares de bioma: escolha artistica declarada,
  ! para a Haruna ajustar contra o biomes.rs dela.
  subroutine gerar_campos(n, mundo_m, mar_m, height, water, river, temp, humid, &
                          mask, iluminar, sol_elev, sol_azim, saida, status)
    integer(c_int), intent(in) :: n, iluminar
    real(c_double), intent(in) :: mundo_m, mar_m
    real(c_float), intent(in) :: sol_elev, sol_azim
    type(c_ptr), intent(in) :: height, water, river, temp, humid, mask, saida
    integer(c_int), intent(out) :: status
    real(c_float), pointer :: fh(:), fw(:), fr(:), ft(:), fu(:)
    integer(1), pointer :: fm(:), px(:)
    integer :: i, j, i0, i1, j0, j1, idx
    real(dp) :: celula, h, agua_nivel, rio, temperatura, umidade
    real(dp) :: dhdx, dhdy, incl, r, g, b, lx, ly, lz, nx, ny, nz, inv, ndotl, escala
    logical :: tem_mask

    status = 0_c_int
    if (n <= 1) then
      status = 1_c_int; return
    end if
    call c_f_pointer(height, fh, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(water, fw, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(river, fr, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(temp, ft, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(humid, fu, [int(n, c_int64_t) * int(n, c_int64_t)])
    tem_mask = .true.
    call c_f_pointer(mask, fm, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(saida, px, [int(n, c_int64_t) * int(n, c_int64_t) * 4_c_int64_t])
    celula = mundo_m / real(n - 1, dp)
    lx = cos(real(sol_elev, dp)) * cos(real(sol_azim, dp))
    ly = cos(real(sol_elev, dp)) * sin(real(sol_azim, dp))
    lz = sin(real(sol_elev, dp))

    !$omp parallel do schedule(static) collapse(2) &
    !$omp& private(i, j, i0, i1, j0, j1, idx, h, agua_nivel, rio, temperatura, &
    !$omp& umidade, dhdx, dhdy, incl, r, g, b, nx, ny, nz, inv, ndotl, escala) &
    !$omp& if(int(n, c_int64_t) * int(n, c_int64_t) > 16384_c_int64_t)
    do j = 0, n - 1
      do i = 0, n - 1
        idx = j * n + i + 1
        if (tem_mask .and. fm(idx) == 0_1) then
          r = 0.05_dp; g = 0.05_dp; b = 0.08_dp
        else
          h = real(fh(idx), dp)
          agua_nivel = real(fw(idx), dp)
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
          call cor_campos(h, agua_nivel, mar_m, rio, temperatura, umidade, incl, r, g, b)
          if (iluminar /= 0_c_int) then
            inv = 1.0_dp / sqrt(dhdx * dhdx + dhdy * dhdy + 1.0_dp)
            nx = -dhdx * inv; ny = -dhdy * inv; nz = inv
            ndotl = max(0.0_dp, nx * lx + ny * ly + nz * lz)
            escala = 0.30_dp + PI * brdf_lambert(1.0_dp) * ndotl * &
                     max(0.0_dp, lz + 0.25_dp)
            r = r * escala; g = g * escala; b = b * escala
          end if
        end if
        px((idx - 1) * 4 + 1) = int(limitar(r) * 255.0_dp, 1)
        px((idx - 1) * 4 + 2) = int(limitar(g) * 255.0_dp, 1)
        px((idx - 1) * 4 + 3) = int(limitar(b) * 255.0_dp, 1)
        px((idx - 1) * 4 + 4) = int(-1, 1)
      end do
    end do
    !$omp end parallel do
  end subroutine gerar_campos

  pure subroutine cor_campos(h, agua_nivel, mar_m, rio, temperatura, umidade, incl, r, g, b)
    real(dp), intent(in) :: h, agua_nivel, mar_m, rio, temperatura, umidade, incl
    real(dp), intent(out) :: r, g, b
    real(dp) :: profundidade, altitude
    profundidade = agua_nivel - h
    altitude = h - mar_m
    if (profundidade > 0.05_dp .or. altitude < 0.0_dp) then
      ! Agua por profundidade: raso claro, fundo escuro.
      r = 0.04_dp; g = 0.22_dp; b = 0.42_dp
      call misturar(r, g, b, 0.25_dp, 0.55_dp, 0.62_dp, &
                    exp(-max(0.0_dp, profundidade) * 0.08_dp))
    else if (altitude < 2.0_dp) then
      r = 0.85_dp; g = 0.76_dp; b = 0.52_dp
    else if (temperatura < 0.18_dp .or. altitude > 1800.0_dp) then
      r = 0.93_dp; g = 0.95_dp; b = 0.98_dp
    else if (incl > 0.9_dp) then
      r = 0.42_dp; g = 0.38_dp; b = 0.35_dp
    else if (umidade < 0.25_dp .and. temperatura > 0.55_dp) then
      r = 0.78_dp; g = 0.64_dp; b = 0.38_dp
    else
      r = 0.24_dp; g = 0.52_dp; b = 0.22_dp
      call misturar(r, g, b, 0.07_dp, 0.30_dp, 0.13_dp, umidade)
      call misturar(r, g, b, 0.45_dp, 0.42_dp, 0.38_dp, &
                    min(1.0_dp, max(0.0_dp, (altitude - 700.0_dp) / 1100.0_dp)))
    end if
    if (rio > 0.15_dp .and. profundidade <= 0.05_dp) then
      call misturar(r, g, b, 0.15_dp, 0.42_dp, 0.58_dp, min(0.85_dp, rio))
    end if
  end subroutine cor_campos

end module ishtar_nucleo

function ishtar_versao() bind(C, name="ishtar_versao") result(v)
  use, intrinsic :: iso_c_binding, only: c_int
  integer(c_int) :: v
  v = 2_c_int
end function ishtar_versao

! Retorna 0 em sucesso, 1 dimensao invalida, 2 tipo desconhecido.
function ishtar_gerar(tipo, semente, largura, altura_px, tempo, sol_elev, sol_azim, saida) &
    bind(C, name="ishtar_gerar") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_int64_t, c_float, c_ptr
  use ishtar_nucleo, only: gerar
  integer(c_int), value :: tipo, largura, altura_px
  integer(c_int64_t), value :: semente
  real(c_float), value :: tempo, sol_elev, sol_azim
  type(c_ptr), value :: saida
  integer(c_int) :: status
  call gerar(tipo, semente, largura, altura_px, tempo, sol_elev, sol_azim, saida, status)
end function ishtar_gerar

! Campos do Enki: n, mundo e mar em metros, cinco campos f32 n*n e
! mask u8 n*n, todos linha a linha j*n+i. iluminar 0 ou 1.
function ishtar_gerar_campos(n, mundo_m, mar_m, height, water, river, temp, humid, &
                             mask, iluminar, sol_elev, sol_azim, saida) &
    bind(C, name="ishtar_gerar_campos") result(status)
  use, intrinsic :: iso_c_binding, only: c_int, c_float, c_double, c_ptr
  use ishtar_nucleo, only: gerar_campos
  integer(c_int), value :: n, iluminar
  real(c_double), value :: mundo_m, mar_m
  real(c_float), value :: sol_elev, sol_azim
  type(c_ptr), value :: height, water, river, temp, humid, mask, saida
  integer(c_int) :: status
  call gerar_campos(n, mundo_m, mar_m, height, water, river, temp, humid, &
                    mask, iluminar, sol_elev, sol_azim, saida, status)
end function ishtar_gerar_campos
