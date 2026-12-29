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
  use, intrinsic :: iso_fortran_env, only: real64
  implicit none
  private
  public :: gerar, gerar_campos, superficie_agua, gerar_normal_agua
  public :: fase_rayleigh, fase_mie, massa_de_ar, dispersao_omega
  public :: fresnel_schlick, f0_agua, ruido_grad, fbm_grad, altura_grad
  public :: agua_campo, ceu_radiancia, brdf_lambert
  public :: densidades_atm, fase_hg, fase_nuvem, sombra_terra
  public :: profundidade_optica, transmitancia_lut, preparar_transmitancia
  public :: perfil_nuvem, densidade_nuvem, genero_info, radiancia_ceu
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
  ! Tabela de profundidade optica ate o topo da atmosfera por altitude
  ! e cosseno do zenite da direcao. Pre-calculo declarado: a integral
  ! direta continua em profundidade_optica e a validacao mede o erro
  ! da interpolacao contra ela.
  integer, parameter :: LUT_NH = 97
  integer, parameter :: LUT_NMU = 257
  real(dp), save :: lut_tau(3, LUT_NH, LUT_NMU)
  logical, save :: lut_pronta = .false.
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
    p = 0.7_dp * fase_hg(mu, 0.8_dp) + 0.3_dp * fase_hg(mu, -0.3_dp)
  end function fase_nuvem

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

  pure subroutine genero_info(genero, zb, zt, sigma, cobertura, escala, ruido, perfil)
    integer, intent(in) :: genero
    real(dp), intent(out) :: zb, zt, sigma, cobertura, escala(3)
    integer, intent(out) :: ruido, perfil
    zb = GEN_ZB(genero); zt = GEN_ZT(genero); sigma = GEN_SIGMA(genero)
    cobertura = GEN_COB(genero); escala = GEN_L(:, genero)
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
  pure subroutine densidade_nuvem(genero, x, h, z, semente, tempo, rho, sigma_ext)
    integer, intent(in) :: genero
    real(dp), intent(in) :: x, h, z, tempo
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: rho, sigma_ext
    real(dp) :: zb, zt, sigma, cobertura, escala(3), u, q(3), f, w, n, cob_u
    integer :: ruido, perfil
    rho = 0.0_dp; sigma_ext = 0.0_dp
    if (genero < 1 .or. genero > N_GENEROS) return
    call genero_info(genero, zb, zt, sigma, cobertura, escala, ruido, perfil)
    if (h < zb .or. h > zt) return
    u = (h - zb) / (zt - zb)
    ! Deriva com o tempo: escolha de apresentacao declarada, 36 km/h.
    q = [(x - tempo * 0.01_dp) / escala(1), h / escala(2), z / escala(3)]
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
        f = fbm3(qg(1) + 1.1_dp * (warp - 0.5_dp), qg(2), &
                 qg(3) + 0.7_dp * (warp - 0.5_dp), semente, 71_c_int64_t)
        w = worley3(qg(1), qg(2), qg(3), semente, 83_c_int64_t)
        n = (1.0_dp - peso_w) * f + peso_w * (1.0_dp - w)
        detalhe = fbm3_n(3.1_dp * qg(1), 2.3_dp * qg(2), &
                       3.1_dp * qg(3), semente, 103_c_int64_t, 2)
        n = n - erosao * detalhe * (1.0_dp - n)
        ! Recalibra media e contraste da realizacao para a cobertura
        ! da tabela continuar valendo: sem isso menos Worley e a
        ! erosao derrubam a cauda acima do limiar 1-C.
        if (perfil == 1) then
          n = 0.475_dp + 1.00_dp * (n - 0.462_dp)
        else if (perfil == 3) then
          n = 0.475_dp + 1.05_dp * (n - 0.455_dp)
        else
          n = 0.475_dp + 1.22_dp * (n - 0.448_dp)
        end if
      end block
    case (3)
      f = fbm3(0.5_dp * q(1), 0.5_dp * q(2), 0.5_dp * q(3), semente, 97_c_int64_t)
      n = fbm3(q(1) + 2.0_dp * f, q(2), q(3), semente, 71_c_int64_t)**2
    case default
      n = fbm3(q(1), q(2), q(3), semente, 71_c_int64_t)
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

  ! Radiancia do ceu com nuvem do genero pedido, 0 sem nuvem, na
  ! direcao d com sol s, vetores unitarios com y para cima.
  subroutine radiancia_ceu(d, s, genero, semente, tempo, passos_ceu, &
                           passos_nuvem, rad, rad_zenite_in)
    real(dp), intent(in) :: d(3), s(3), tempo
    integer, intent(in) :: genero, passos_ceu, passos_nuvem
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: rad(3)
    real(dp), intent(in), optional :: rad_zenite_in(3)
    real(dp) :: origem(3), b, disc, t_max, ds, t, ponto(3), h, mu
    real(dp) :: rho_r, rho_m, rho_o, tau_vista(3), trans_vista(3), trans_sol(3)
    real(dp) :: pr, pm, vis, rad_ceu(3), rad_zenite(3), zenite(3)
    integer :: i, c
    origem = [0.0_dp, R_TERRA + OBS_ALT, 0.0_dp]
    mu = max(-1.0_dp, min(1.0_dp, dot_product(d, s)))
    pr = fase_rayleigh(mu); pm = fase_mie(mu, G_MIE)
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
      vis = sombra_terra(ponto, s)
      if (vis > 0.0_dp) then
        call transmitancia_lut(h, dot_product(ponto, s) / &
                               sqrt(dot_product(ponto, ponto)), trans_sol)
      else
        trans_sol = 0.0_dp
      end if
      do c = 1, 3
        trans_vista(c) = exp(-(tau_vista(c) + 0.5_dp * ds * &
          (BETA_R(c) * rho_r + BETA_M_EXT * rho_m + BETA_O(c) * rho_o)))
        rad_ceu(c) = rad_ceu(c) + E_SOL * trans_vista(c) * trans_sol(c) * vis * &
          (BETA_R(c) * rho_r * pr + BETA_M_ESP * rho_m * pm) * ds
        tau_vista(c) = tau_vista(c) + ds * &
          (BETA_R(c) * rho_r + BETA_M_EXT * rho_m + BETA_O(c) * rho_o)
      end do
    end do
    rad = rad_ceu
    if (genero < 1 .or. genero > N_GENEROS) return
    if (present(rad_zenite_in)) then
      rad_zenite = rad_zenite_in
    else
      zenite = [0.0_dp, 1.0_dp, 0.0_dp]
      call radiancia_ceu_sem_nuvem(zenite, s, passos_ceu, rad_zenite)
    end if
    call integrar_nuvem(origem, d, s, genero, semente, tempo, &
                        passos_nuvem, mu, rad_ceu, rad_zenite, rad)
  end subroutine radiancia_ceu

  subroutine radiancia_ceu_sem_nuvem(d, s, passos_ceu, rad)
    real(dp), intent(in) :: d(3), s(3)
    integer, intent(in) :: passos_ceu
    real(dp), intent(out) :: rad(3)
    call radiancia_ceu(d, s, 0, 0_c_int64_t, 0.0_dp, passos_ceu, 1, rad)
  end subroutine radiancia_ceu_sem_nuvem

  subroutine integrar_nuvem(origem, d, s, genero, semente, tempo, passos, &
                            mu, rad_ceu, rad_zenite, rad)
    real(dp), intent(in) :: origem(3), d(3), s(3), tempo, mu
    real(dp), intent(in) :: rad_ceu(3), rad_zenite(3)
    integer, intent(in) :: genero, passos
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: rad(3)
    real(dp) :: zb, zt, sigma, cobertura, escala(3), seg(2, 2)
    real(dp) :: ln(3), tn, t0, t1, ds, t, ponto(3), h, u, rho, sigma_ext, a
    real(dp) :: trans_sol(3), trans_vista(3), tau_obs(3), tau_ponto(3)
    real(dp) :: luz(3), amb(3), vis, pn, tau_s
    integer :: ruido, perfil, nseg, k, i, ordem
    call genero_info(genero, zb, zt, sigma, cobertura, escala, ruido, perfil)
    call segmentos_camada(origem, d, zb, zt, seg, nseg)
    ! Profundidade optica do observador ate o topo na direcao da vista:
    ! constante no raio, sai do laco de passos.
    call tau_lut(OBS_ALT, d(2), tau_obs)
    ln = 0.0_dp; tn = 1.0_dp
    pn = fase_nuvem(mu)
    do k = 1, nseg
      t0 = seg(1, k); t1 = seg(2, k)
      ds = (t1 - t0) / real(max(1, passos), dp)
      do i = 1, max(1, passos)
        if (tn < 0.001_dp) exit
        t = t0 + (real(i, dp) - 0.5_dp) * ds
        ponto = origem + t * d
        h = sqrt(dot_product(ponto, ponto)) - R_TERRA
        call densidade_nuvem(genero, ponto(1), h, ponto(3), semente, &
                             tempo, rho, sigma_ext)
        if (sigma_ext <= 0.0_dp) cycle
        u = (h - zb) / (zt - zb)
        vis = sombra_terra(ponto, s)
        if (vis > 0.0_dp) then
          call transmitancia_lut(h, dot_product(ponto, s) / &
                                 sqrt(dot_product(ponto, ponto)), trans_sol)
          tau_s = tau_nuvem_sol(ponto, s, genero, semente, tempo)
          luz = 0.0_dp
          do ordem = 0, 2
            luz = luz + E_SOL * trans_sol * vis * (0.5_dp**ordem) * pn * &
                  exp(-(0.5_dp**ordem) * tau_s)
          end do
        else
          luz = 0.0_dp
        end if
        amb = rad_zenite * (0.5_dp + 0.5_dp * u)
        ! Tatm(O,P): profundidade optica do observador ate o topo na
        ! direcao da vista menos a do ponto ate o topo na mesma
        ! direcao, as duas pela tabela. E a integral no trecho O a P.
        call tau_lut(h, dot_product(ponto, d) / &
                     sqrt(dot_product(ponto, ponto)), tau_ponto)
        trans_vista = exp(-max(0.0_dp, tau_obs - tau_ponto))
        a = exp(-sigma_ext * ds)
        ln = ln + tn * trans_vista * (luz + amb) * (1.0_dp - a)
        tn = tn * a
      end do
    end do
    rad = ln + tn * rad_ceu
    if (any(rad /= rad)) rad = rad_ceu
  end subroutine integrar_nuvem

  ! Integral de sigma_ext do ponto ate sair da camada na direcao do
  ! Sol, quadratura do ponto medio por segmento: uma avaliacao nova
  ! por segmento em vez de duas ou tres, corte de custo declarado na
  ! marcha de sombra. Para camadas finas o erro fica na escala do
  ! passo de nuvem, medido contra a referencia no validar.sh.
  function tau_nuvem_sol(ponto, s, genero, semente, tempo) &
      result(tau_s)
    real(dp), intent(in) :: ponto(3), s(3), tempo
    integer, intent(in) :: genero
    integer(c_int64_t), intent(in) :: semente
    real(dp) :: tau_s, zb, zt, sigma, cobertura, escala(3), seg(2, 2)
    real(dp) :: p(3), h, rho, sigma_meio, comprimento
    integer :: ruido, perfil, nseg, k
    call genero_info(genero, zb, zt, sigma, cobertura, escala, ruido, perfil)
    call segmentos_camada(ponto, s, zb, zt, seg, nseg)
    tau_s = 0.0_dp
    do k = 1, nseg
      comprimento = seg(2, k) - seg(1, k)
      if (comprimento <= 0.0_dp) cycle
      p = ponto + 0.5_dp * (seg(1, k) + seg(2, k)) * s
      h = sqrt(dot_product(p, p)) - R_TERRA
      call densidade_nuvem(genero, p(1), h, p(3), semente, tempo, &
                           rho, sigma_meio)
      tau_s = tau_s + comprimento * sigma_meio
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
    ! Mapeamento dos especialistas: Cor = 1 - exp(-k L), k = 1,
    ! pixel proporcional a Cor^(1/2.2).
    r = limitar((1.0_dp - exp(-max(0.0_dp, v)))**(1.0_dp / 2.2_dp))
  end function tom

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
    if (largura <= 0 .or. altura_px <= 0) then
      status = 1_c_int; return
    end if
    if (tipo < 1_c_int .or. tipo > 4_c_int) then
      status = 2_c_int; return
    end if
    if (genero < 0_c_int .or. genero > int(N_GENEROS, c_int)) then
      status = 3_c_int; return
    end if
    call c_f_pointer(saida, px, [int(largura, c_int64_t) * int(altura_px, c_int64_t) * 4_c_int64_t])
    t_s = real(tempo, dp); elev_s = real(sol_elev, dp); azim_s = real(sol_azim, dp)
    lx = cos(elev_s) * cos(azim_s)
    ly = cos(elev_s) * sin(azim_s)
    lz = sin(elev_s)
    call preparar_transmitancia()
    sol = [lx, lz, ly]
    zenite = [0.0_dp, 1.0_dp, 0.0_dp]
    call radiancia_ceu(zenite, sol, 0, semente, t_s, 32, 1, rad_zenite)
    ceu_ref = [tom(rad_zenite(1)), tom(rad_zenite(2)), tom(rad_zenite(3))]
    if (tipo == TIPO_CEU) then
      call gerar_ceu(largura, altura_px, t_s, elev_s, azim_s, int(genero), &
                     semente, rad_zenite, px)
      return
    end if
    call preparar_ondas(semente, comp_m, comp_n, comp_amp, comp_fase, &
                        comp_omega, comp_kx, comp_ky)
    !$omp parallel do schedule(static) collapse(2) &
    !$omp& private(x, y, u, v, r, g, b, i) &
    !$omp& if(int(largura, c_int64_t) * int(altura_px, c_int64_t) > 16384_c_int64_t)
    do y = 0, altura_px - 1
      do x = 0, largura - 1
        v = real(y, dp) / real(altura_px, dp)
        u = real(x, dp) / real(largura, dp)
        select case (tipo)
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

  ! Panorama de ceu: a atmosfera e a nuvem sao de baixa frequencia no
  ! equiretangular, entao pedidos a partir de 512x256 sao calculados em
  ! metade de cada eixo e ampliados por bilinear periodico no azimute.
  ! A borda do horizonte e o sol continuam no mesmo lugar; o custo cai
  ! por quatro. Pedidos menores (preview 192x96) ficam em resolucao
  ! cheia.
  subroutine gerar_ceu(largura, altura_px, tempo, elev_s, azim_s, genero, &
                       semente, rad_zenite, px)
    integer, intent(in) :: largura, altura_px, genero
    real(dp), intent(in) :: tempo, elev_s, azim_s, rad_zenite(3)
    integer(c_int64_t), intent(in) :: semente
    integer(1), pointer, intent(inout) :: px(:)
    integer :: lw, lh, x, y, i
    real(dp) :: r, g, b
    integer(1), allocatable :: buf(:)
    lw = largura; lh = altura_px
    if (largura >= 512 .and. altura_px >= 256) then
      lw = max(2, (largura + 1) / 2)
      lh = max(2, (altura_px + 1) / 2)
    end if
    allocate(buf(int(lw, c_int64_t) * int(lh, c_int64_t) * 4_c_int64_t))
    !$omp parallel do schedule(static) collapse(2) private(x, y, r, g, b, i) &
    !$omp& if(int(lw, c_int64_t) * int(lh, c_int64_t) > 16384_c_int64_t)
    do y = 0, lh - 1
      do x = 0, lw - 1
        call pixel_ceu(x, y, lw, lh, tempo, elev_s, azim_s, genero, semente, &
                       rad_zenite, r, g, b)
        i = (y * lw + x) * 4
        buf(i + 1) = int(limitar(r) * 255.0_dp, 1)
        buf(i + 2) = int(limitar(g) * 255.0_dp, 1)
        buf(i + 3) = int(limitar(b) * 255.0_dp, 1)
        buf(i + 4) = -1_1
      end do
    end do
    !$omp end parallel do
    if (lw == largura .and. lh == altura_px) then
      px(1:size(buf)) = buf
    else
      call ampliar_ceu(buf, lw, lh, px, largura, altura_px)
    end if
    deallocate(buf)
  end subroutine gerar_ceu

  ! Bilinear RGBA8 com borda horizontal periodica (emenda do panorama).
  subroutine ampliar_ceu(origem, lw, lh, destino, w, h)
    integer, intent(in) :: lw, lh, w, h
    integer(1), intent(in) :: origem(:)
    integer(1), pointer, intent(inout) :: destino(:)
    integer :: x, y, x0, x1, y0, y1, c
    real(dp) :: sx, sy, fx, fy, w00, w10, w01, w11, valor
    do y = 0, h - 1
      sy = (real(y, dp) + 0.5_dp) * real(lh, dp) / real(h, dp) - 0.5_dp
      y0 = int(floor(sy))
      fy = sy - real(y0, dp)
      if (y0 < 0) then
        y0 = 0; fy = 0.0_dp
      end if
      y1 = min(lh - 1, y0 + 1)
      if (y0 > lh - 1) then
        y0 = lh - 1; y1 = lh - 1; fy = 0.0_dp
      end if
      do x = 0, w - 1
        sx = (real(x, dp) + 0.5_dp) * real(lw, dp) / real(w, dp) - 0.5_dp
        x0 = int(floor(sx))
        fx = sx - real(x0, dp)
        x1 = modulo(x0 + 1, lw)
        x0 = modulo(x0, lw)
        w00 = (1.0_dp - fx) * (1.0_dp - fy)
        w10 = fx * (1.0_dp - fy)
        w01 = (1.0_dp - fx) * fy
        w11 = fx * fy
        do c = 1, 3
          valor = real(origem((y0 * lw + x0) * 4 + c), dp) * w00 + &
                  real(origem((y0 * lw + x1) * 4 + c), dp) * w10 + &
                  real(origem((y1 * lw + x0) * 4 + c), dp) * w01 + &
                  real(origem((y1 * lw + x1) * 4 + c), dp) * w11
          destino((y * w + x) * 4 + c) = int(valor + 0.5_dp, 1)
        end do
        destino((y * w + x) * 4 + 4) = -1_1
      end do
    end do
  end subroutine ampliar_ceu

  subroutine pixel_ceu(x, y, largura, altura_px, tempo, elev_s, azim_s, &
                       genero, semente, rad_zenite, r, g, b)
    integer, intent(in) :: x, y, largura, altura_px, genero
    real(dp), intent(in) :: tempo, elev_s, azim_s, rad_zenite(3)
    integer(c_int64_t), intent(in) :: semente
    real(dp), intent(out) :: r, g, b
    real(dp) :: phi, theta, d(3), sol(3), rad(3), morro, lixo1, lixo2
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
      r = 0.0_dp; g = 0.0_dp; b = 0.0_dp
      return
    end if
    block
      integer, parameter :: PASSOS_GENERO(10) = &
        [8, 12, 8, 12, 10, 8, 12, 8, 12, 12]
      integer :: passos_nuvem
      passos_nuvem = 1
      if (genero >= 1 .and. genero <= N_GENEROS) &
        passos_nuvem = PASSOS_GENERO(genero)
      call radiancia_ceu(d, sol, genero, semente, tempo, 32, &
                         passos_nuvem, rad, rad_zenite)
    end block
    r = tom(rad(1)); g = tom(rad(2)); b = tom(rad(3))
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
    r = 0.05_dp + fres * ceu_ref_tom(1) * 18.0_dp + espec * 1.6_dp
    g = 0.30_dp + fres * ceu_ref_tom(2) * 18.0_dp + espec * 1.5_dp
    b = 0.48_dp + fres * ceu_ref_tom(3) * 18.0_dp + espec * 1.2_dp
    r = r * (0.82_dp + 0.36_dp * detalhe)
    g = g * (0.82_dp + 0.36_dp * detalhe)
    b = b * (0.82_dp + 0.36_dp * detalhe)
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
    if (n <= 1) then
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
    if (largura <= 0 .or. altura_px <= 0) then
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
        px(i + 1) = int((nx * 0.5_dp + 0.5_dp) * 255.0_dp, 1)
        px(i + 2) = int((ny * 0.5_dp + 0.5_dp) * 255.0_dp, 1)
        px(i + 3) = int((nz * 0.5_dp + 0.5_dp) * 255.0_dp, 1)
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
    real(c_float), allocatable, target :: nivel(:), prof(:)
    integer(c_int) :: status_sup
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
    call c_f_pointer(river, fr, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(temp, ft, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(humid, fu, [int(n, c_int64_t) * int(n, c_int64_t)])
    tem_mask = .true.
    call c_f_pointer(mask, fm, [int(n, c_int64_t) * int(n, c_int64_t)])
    call c_f_pointer(saida, px, [int(n, c_int64_t) * int(n, c_int64_t) * 4_c_int64_t])
    allocate(nivel(int(n, c_int64_t) * int(n, c_int64_t)), &
             prof(int(n, c_int64_t) * int(n, c_int64_t)))
    call superficie_agua(n, mundo_m, mar_m, height, river, mask, &
                         c_loc(nivel), c_loc(prof), status_sup)
    if (status_sup /= 0_c_int) then
      status = status_sup; return
    end if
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
