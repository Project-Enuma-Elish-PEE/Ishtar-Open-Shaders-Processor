! Suite de validacao matematica da Ishtar, iteracao 3.
! Cada teste compara contra solucao conhecida, integral fechada ou
! convergencia de diferenca finita central. Sai com codigo 1 se algo
! falhar. Rodar com ./validar.sh na raiz do repositorio.
program validacao
  use ishtar_nucleo
  use, intrinsic :: iso_c_binding, only: c_int64_t
  implicit none
  integer :: falhas, i, j
  real(dp) :: soma, mu, dmu, erro, h, u0, v0
  real(dp) :: val, du, dv, vp, vm, du_fd, dv_fd, erro_ant, razao
  real(dp) :: rad(3), k, omega, esperado
  real(dp) :: rho_r, rho_m, rho_o, tau(3), trans(3), d(3), sol(3)
  real(dp) :: rad_ref(3), zb, zt, sigma, cobertura, escala(3)
  real(dp) :: rho, sigma_ext, ponto(3)
  integer :: ruido, perfil, genero, passos
  real(dp), parameter :: PI = 3.14159265358979323846_dp

  falhas = 0
  write(*,'(a)') "validacao matematica Ishtar, precisao dupla"

  ! 1. Fase Rayleigh normalizada: 2pi * integral_{-1}^{1} P(mu) dmu = 1.
  soma = 0.0_dp; dmu = 2.0_dp / 200000.0_dp
  do i = 0, 200000
    mu = -1.0_dp + real(i, dp) * dmu
    soma = soma + fase_rayleigh(mu) * peso_simpson(i, 200000)
  end do
  soma = 2.0_dp * PI * soma * dmu / 3.0_dp
  call checar("integral da fase Rayleigh = 1", abs(soma - 1.0_dp), 1.0e-10_dp)

  ! 2. Fase Mie Cornette-Shanks normalizada, g = 0.8.
  soma = 0.0_dp
  do i = 0, 400000
    mu = -1.0_dp + real(i, dp) * (2.0_dp / 400000.0_dp)
    soma = soma + fase_mie(mu, 0.8_dp) * peso_simpson(i, 400000)
  end do
  soma = 2.0_dp * PI * soma * (2.0_dp / 400000.0_dp) / 3.0_dp
  call checar("integral da fase Mie g=0.8 = 1", abs(soma - 1.0_dp), 1.0e-7_dp)

  ! 3. Massa de ar: zenite perto de 1, horizonte perto de 38 e monotona.
  call checar("massa de ar no zenite - 1", abs(massa_de_ar(0.0_dp) - 1.0_dp), 2.0e-3_dp)
  erro = abs(massa_de_ar(PI / 2.0_dp) - 37.92_dp)
  write(*,'(a,f10.4)') "  massa de ar no horizonte: ", massa_de_ar(PI / 2.0_dp)
  call checar("massa de ar no horizonte perto de 37.92", erro, 0.5_dp)
  erro = 0.0_dp
  do i = 1, 90
    if (massa_de_ar(real(i, dp) * PI / 180.0_dp) < &
        massa_de_ar(real(i - 1, dp) * PI / 180.0_dp)) erro = erro + 1.0_dp
  end do
  call checar("massa de ar monotona de 0 a 90 graus, violacoes", erro, 0.0_dp)

  ! 4. Dispersao: omega^2 = g k tanh(k h) em grade de k e profundidades.
  erro = 0.0_dp
  do i = 1, 200
    k = 0.01_dp * (1.05_dp**i)
    do j = 1, 5
      omega = dispersao_omega(k, real(j, dp) * 3.0_dp)
      esperado = sqrt(9.80665_dp * k * tanh(k * real(j, dp) * 3.0_dp))
      erro = max(erro, abs(omega - esperado) / esperado)
    end do
  end do
  call checar("dispersao omega contra formula, erro relativo max", erro, 1.0e-13_dp)
  ! Limite raso: c = sqrt(g h). Limite fundo: c = sqrt(g/k).
  erro = abs(dispersao_omega(0.001_dp, 2.0_dp) / 0.001_dp - sqrt(9.80665_dp * 2.0_dp)) &
         / sqrt(9.80665_dp * 2.0_dp)
  call checar("limite raso c = sqrt(g h), erro relativo", erro, 1.0e-5_dp)
  erro = abs(dispersao_omega(10.0_dp, 100.0_dp) / 10.0_dp - sqrt(9.80665_dp / 10.0_dp)) &
         / sqrt(9.80665_dp / 10.0_dp)
  call checar("limite fundo c = sqrt(g/k), erro relativo", erro, 1.0e-12_dp)

  ! 5. Fresnel: F0 da agua e limite rasante 1.
  write(*,'(a,f10.6)') "  F0 da agua: ", f0_agua()
  call checar("F0 da agua perto de 0.0204", abs(f0_agua() - 0.020373_dp), 1.0e-5_dp)
  call checar("Fresnel rasante = 1", abs(fresnel_schlick(0.0_dp, f0_agua()) - 1.0_dp), 1.0e-14_dp)
  call checar("Fresnel normal = F0", abs(fresnel_schlick(1.0_dp, f0_agua()) - f0_agua()), 1.0e-14_dp)

  ! 6. Energia de Lambert: integral hemisferica de (albedo/pi) cos = albedo.
  soma = 0.0_dp; dmu = 1.0_dp / 200000.0_dp
  do i = 0, 200000
    mu = real(i, dp) * dmu
    soma = soma + brdf_lambert(0.7_dp) * mu * peso_simpson(i, 200000)
  end do
  soma = 2.0_dp * PI * soma * dmu / 3.0_dp
  call checar("energia Lambert albedo 0.7 sai 0.7", abs(soma - 0.7_dp), 1.0e-12_dp)

  ! 7. Gradiente analitico do fBm contra diferenca central, convergencia.
  u0 = 0.371_dp; v0 = 0.613_dp
  call fbm_grad(u0, v0, 8_c_int64_t, 42_c_int64_t, 11_c_int64_t, 5, val, du, dv)
  erro_ant = 0.0_dp
  write(*,'(a)') "  convergencia gradiente fBm, erro contra diferenca central:"
  do i = 2, 7
    h = 10.0_dp**(-i)
    call fbm_grad(u0 + h, v0, 8_c_int64_t, 42_c_int64_t, 11_c_int64_t, 5, vp, du_fd, dv_fd)
    call fbm_grad(u0 - h, v0, 8_c_int64_t, 42_c_int64_t, 11_c_int64_t, 5, vm, du_fd, dv_fd)
    du_fd = (vp - vm) / (2.0_dp * h)
    call fbm_grad(u0, v0 + h, 8_c_int64_t, 42_c_int64_t, 11_c_int64_t, 5, vp, du_fd, dv_fd)
    call fbm_grad(u0, v0 - h, 8_c_int64_t, 42_c_int64_t, 11_c_int64_t, 5, vm, du_fd, dv_fd)
    dv_fd = (vp - vm) / (2.0_dp * h)
    ! Recalcula du_fd sem sobrescrever: usa variaveis separadas abaixo.
    erro = erro_gradiente(u0, v0, h, du, dv)
    if (erro_ant > 0.0_dp) then
      razao = erro_ant / max(erro, 1.0e-300_dp)
      write(*,'(a,es10.2,a,es12.5,a,f8.2)') "    h=", h, " erro=", erro, " razao=", razao
    else
      write(*,'(a,es10.2,a,es12.5)') "    h=", h, " erro=", erro
    end if
    erro_ant = erro
  end do
  call checar("gradiente fBm erro final abaixo de 1e-8", erro, 1.0e-8_dp)

  ! 8. Gradiente analitico da altura e da agua contra diferenca central.
  call altura_grad(u0, v0, 42_c_int64_t, val, du, dv)
  erro = erro_altura(u0, v0, 1.0e-7_dp, du, dv)
  call checar("gradiente altura erro h=1e-7", erro, 1.0e-8_dp)
  erro = erro_agua(u0, v0, 1.0e-6_dp)
  call checar("gradiente agua erro h=1e-6, m/m", erro, 1.0e-7_dp)

  ! 9. Fechamento de tile: campo igual em u=0 e u=1, v=0 e v=1.
  erro = 0.0_dp
  do i = 0, 64
    u0 = real(i, dp) / 64.0_dp
    call fbm_grad(u0, 0.0_dp, 8_c_int64_t, 7_c_int64_t, 11_c_int64_t, 5, vp, du, dv)
    call fbm_grad(u0, 1.0_dp, 8_c_int64_t, 7_c_int64_t, 11_c_int64_t, 5, vm, du, dv)
    erro = max(erro, abs(vp - vm))
    call fbm_grad(0.0_dp, u0, 8_c_int64_t, 7_c_int64_t, 11_c_int64_t, 5, vp, du, dv)
    call fbm_grad(1.0_dp, u0, 8_c_int64_t, 7_c_int64_t, 11_c_int64_t, 5, vm, du, dv)
    erro = max(erro, abs(vp - vm))
  end do
  call checar("tile fBm fecha nas bordas, diferenca max", erro, 1.0e-12_dp)
  erro = erro_tile_agua()
  call checar("tile agua fecha nas bordas, diferenca max m", erro, 1.0e-12_dp)

  ! 10. Ceu: radiancia finita, nao negativa e azul maior que vermelho
  ! com sol alto olhando para cima, assinatura do Rayleigh.
  call ceu_radiancia(0.9_dp, 0.85_dp, 0.2_dp, rad)
  write(*,'(a,3es14.6)') "  radiancia ceu sol alto RGB: ", rad
  erro = 0.0_dp
  if (any(rad < 0.0_dp) .or. any(rad /= rad)) erro = 1.0_dp
  call checar("ceu radiancia finita e nao negativa, violacao", erro, 0.0_dp)
  erro = 0.0_dp
  if (.not. (rad(3) > rad(2) .and. rad(2) > rad(1))) erro = 1.0_dp
  call checar("ceu azul maior que verde maior que vermelho, violacao", erro, 0.0_dp)
  call ceu_radiancia(0.05_dp, 0.02_dp, 0.99_dp, rad)
  write(*,'(a,3es14.6)') "  radiancia ceu por do sol RGB: ", rad
  erro = 0.0_dp
  if (any(rad < 0.0_dp) .or. any(rad /= rad)) erro = 1.0_dp
  call checar("por do sol finito e nao negativo, violacao", erro, 0.0_dp)

  ! 11. Densidades da atmosfera nos pontos conhecidos.
  call densidades_atm(0.0_dp, rho_r, rho_m, rho_o)
  call checar("densidade no solo rhoR=rhoM=1 rhoO=0", &
    max(abs(rho_r - 1.0_dp), abs(rho_m - 1.0_dp), abs(rho_o)), 1.0e-14_dp)
  call densidades_atm(8.0_dp, rho_r, rho_m, rho_o)
  call checar("rhoR em 8 km = exp(-1)", abs(rho_r - exp(-1.0_dp)), 1.0e-14_dp)
  call densidades_atm(25.0_dp, rho_r, rho_m, rho_o)
  call checar("rhoO no pico de 25 km = 1", abs(rho_o - 1.0_dp), 1.0e-14_dp)
  call densidades_atm(40.0_dp, rho_r, rho_m, rho_o)
  call checar("rhoO em 40 km = 0", abs(rho_o), 1.0e-14_dp)

  ! 12. Fase Henyey-Greenstein e fase da nuvem normalizadas.
  do j = 1, 2
    soma = 0.0_dp
    do i = 0, 400000
      mu = -1.0_dp + real(i, dp) * (2.0_dp / 400000.0_dp)
      if (j == 1) then
        soma = soma + fase_hg(mu, 0.8_dp) * peso_simpson(i, 400000)
      else
        soma = soma + fase_nuvem(mu) * peso_simpson(i, 400000)
      end if
    end do
    soma = 2.0_dp * PI * soma * (2.0_dp / 400000.0_dp) / 3.0_dp
    if (j == 1) then
      call checar("integral da fase HG g=0.8 = 1", abs(soma - 1.0_dp), 1.0e-7_dp)
    else
      call checar("integral da fase da nuvem = 1", abs(soma - 1.0_dp), 1.0e-7_dp)
    end if
  end do

  ! 13. Transmitancia vertical contra a integral analitica das
  ! densidades: Rayleigh 8(1-exp(-60/8)), Mie 1.2(1-exp(-50)) e
  ! ozonio com integral 15 km do triangulo entre 10 e 40 km.
  call profundidade_optica(0.0_dp, 1.0_dp, tau, 4096)
  esperado = 0.0_dp
  erro = 0.0_dp
  block
    real(dp) :: beta_r(3), beta_o(3), tau_esp(3)
    beta_r = [5.802e-3_dp, 13.558e-3_dp, 33.100e-3_dp]
    beta_o = [0.650e-3_dp, 1.881e-3_dp, 0.085e-3_dp]
    tau_esp = beta_r * 8.0_dp * (1.0_dp - exp(-60.0_dp / 8.0_dp)) + &
              8.396e-3_dp * 1.2_dp + beta_o * 15.0_dp
    erro = maxval(abs(tau - tau_esp) / tau_esp)
    write(*,'(a,3es14.6)') "  tau vertical RGB: ", tau
  end block
  call checar("tau vertical contra analitico, erro relativo max", erro, 1.0e-5_dp)
  call transmitancia_lut(0.0_dp, 1.0_dp, trans)
  erro = maxval(abs(trans - exp(-tau)) / exp(-tau))
  call checar("transmitancia da tabela no zenite, erro relativo", erro, 5.0e-3_dp)
  ! Erro da tabela contra a integral direta em grade de altitude e mu.
  erro = 0.0_dp
  do i = 0, 12
    do j = 0, 20
      h = 30.0_dp * (real(i, dp) / 12.0_dp)**2
      mu = -0.2_dp + 1.2_dp * real(j, dp) / 20.0_dp
      ! Abaixo do limbo a sombra da Terra zera o termo e a tabela nao
      ! e usada; a descontinuidade ali e da geometria, nao da tabela.
      if (mu < -sqrt(max(0.0_dp, 1.0_dp - (6360.0_dp / (6360.0_dp + h))**2)) &
          + 0.01_dp) cycle
      call profundidade_optica(h, mu, tau, 1024)
      call transmitancia_lut(h, mu, trans)
      erro = max(erro, maxval(abs(trans - exp(-tau))))
    end do
  end do
  write(*,'(a,es14.6)') "  erro max da tabela de transmitancia: ", erro
  call checar("tabela de transmitancia contra integral direta", erro, 5.0e-3_dp)

  ! 14. Sombra da Terra: noite no solo, dia no alto do mesmo lado.
  sol = [0.0_dp, 0.05_dp, sqrt(1.0_dp - 0.05_dp**2)]
  ponto = [0.0_dp, 6360.6_dp, 0.0_dp]
  erro = abs(sombra_terra(ponto, sol) - 1.0_dp)
  ponto = [0.0_dp, -6360.6_dp, 0.0_dp]
  erro = erro + abs(sombra_terra(ponto, sol))
  sol = [0.0_dp, 0.0_dp, 1.0_dp]
  ponto = [0.0_dp, -6360.6_dp, 0.0_dp]
  erro = erro + abs(sombra_terra(ponto, sol) - 1.0_dp)
  call checar("sombra da Terra dia e noite, violacao", erro, 0.0_dp)

  ! 15. Tabela dos generos, perfil nas bordas e densidade na faixa.
  erro = 0.0_dp
  do genero = 1, N_GENEROS
    call genero_info(genero, zb, zt, sigma, cobertura, escala, ruido, perfil)
    if (zt <= zb .or. sigma <= 0.0_dp .or. cobertura <= 0.0_dp .or. &
        cobertura > 1.0_dp .or. any(escala <= 0.0_dp)) erro = erro + 1.0_dp
    if (abs(perfil_nuvem(genero, 0.0_dp)) > 1.0e-14_dp) erro = erro + 1.0_dp
    if (abs(perfil_nuvem(genero, 1.0_dp)) > 1.0e-14_dp) erro = erro + 1.0_dp
    if (perfil_nuvem(genero, 0.5_dp) <= 0.0_dp) erro = erro + 1.0_dp
    call densidade_nuvem(genero, 1.3_dp, zb - 0.1_dp, -2.1_dp, &
                         7_c_int64_t, 0.0_dp, rho, sigma_ext)
    if (rho /= 0.0_dp .or. sigma_ext /= 0.0_dp) erro = erro + 1.0_dp
    do i = 1, 40
      h = zb + (zt - zb) * real(i, dp) / 41.0_dp
      call densidade_nuvem(genero, real(i, dp) * 0.37_dp, h, &
                           real(i, dp) * (-0.53_dp), 7_c_int64_t, 0.0_dp, &
                           rho, sigma_ext)
      if (rho < 0.0_dp .or. rho > 1.0_dp .or. rho /= rho) erro = erro + 1.0_dp
      if (abs(sigma_ext - sigma * rho) > 1.0e-12_dp) erro = erro + 1.0_dp
    end do
  end do
  call checar("10 generos: tabela, perfil e densidade, violacoes", erro, 0.0_dp)
  call genero_info(9, zb, zt, sigma, cobertura, escala, ruido, perfil)
  erro = abs(zb - 1.0_dp) + abs(zt - 2.5_dp) + abs(sigma - 40.0_dp) + &
         abs(cobertura - 0.35_dp)
  call checar("cumulus confere com a tabela", erro, 1.0e-12_dp)
  call genero_info(10, zb, zt, sigma, cobertura, escala, ruido, perfil)
  erro = abs(zb - 1.0_dp) + abs(zt - 12.0_dp) + abs(sigma - 60.0_dp)
  call checar("cumulonimbus confere com a tabela", erro, 1.0e-12_dp)

  ! 16. Convergencia da integracao do ceu sem nuvem com N de passos,
  ! referencia N=256 na mesma direcao e sol dos especialistas.
  d = [cos(0.35_dp) * cos(0.7_dp), sin(0.35_dp), cos(0.35_dp) * sin(0.7_dp)]
  sol = [cos(0.35_dp) * cos(0.7_dp), sin(0.35_dp), cos(0.35_dp) * sin(0.7_dp)]
  d = [cos(0.20_dp) * cos(0.2_dp), sin(0.20_dp), cos(0.20_dp) * sin(0.2_dp)]
  call radiancia_ceu(d, sol, 0, 7_c_int64_t, 0.0_dp, 256, 1, rad_ref)
  write(*,'(a)') "  convergencia ceu sem nuvem, erro relativo contra N=256:"
  erro_ant = 0.0_dp
  do j = 1, 5
    passos = 8 * 2**(j - 1)
    call radiancia_ceu(d, sol, 0, 7_c_int64_t, 0.0_dp, passos, 1, rad)
    erro = maxval(abs(rad - rad_ref) / max(rad_ref, 1.0e-12_dp))
    write(*,'(a,i4,a,es14.6)') "    N=", passos, " erro=", erro
    if (passos == 32) erro_ant = erro
  end do
  call checar("ceu N=32 contra N=256, erro relativo", erro_ant, 2.0e-2_dp)

  ! 17. Convergencia da integracao da nuvem, cumulus, referencia 128.
  call radiancia_ceu(d, sol, 9, 7_c_int64_t, 0.0_dp, 32, 128, rad_ref)
  write(*,'(a)') "  convergencia nuvem cumulus, erro relativo contra 128 passos:"
  erro_ant = 0.0_dp
  do j = 1, 5
    passos = 8 * 2**(j - 1)
    if (j == 5) passos = 48
    call radiancia_ceu(d, sol, 9, 7_c_int64_t, 0.0_dp, 32, passos, rad)
    erro = maxval(abs(rad - rad_ref) / max(rad_ref, 1.0e-12_dp))
    write(*,'(a,i4,a,es14.6)') "    passos=", passos, " erro=", erro
    if (passos == 48) erro_ant = erro
  end do
  call checar("nuvem 48 passos contra 128, erro relativo", erro_ant, 5.0e-2_dp)

  ! 18. Ceu fisico: zenite azul, por do sol avermelha a razao R/B.
  d = [0.0_dp, 1.0_dp, 0.0_dp]
  sol = [cos(0.9_dp), sin(0.9_dp), 0.0_dp]
  call radiancia_ceu(d, sol, 0, 7_c_int64_t, 0.0_dp, 32, 1, rad)
  write(*,'(a,3es14.6)') "  radiancia zenite fisico RGB: ", rad
  erro = 0.0_dp
  if (.not. (rad(3) > rad(2) .and. rad(2) > rad(1))) erro = 1.0_dp
  call checar("zenite fisico azul maior que verde maior que vermelho", erro, 0.0_dp)
  block
    real(dp) :: razao_dia, razao_sol
    razao_dia = rad(1) / rad(3)
    d = [cos(0.02_dp), sin(0.02_dp), 0.0_dp]
    sol = [cos(0.05_dp), sin(0.05_dp), 0.0_dp]
    call radiancia_ceu(d, sol, 0, 7_c_int64_t, 0.0_dp, 32, 1, rad)
    write(*,'(a,3es14.6)') "  radiancia por do sol fisico RGB: ", rad
    razao_sol = rad(1) / max(rad(3), 1.0e-12_dp)
    erro = 0.0_dp
    if (any(rad < 0.0_dp) .or. any(rad /= rad)) erro = 1.0_dp
    if (razao_sol <= razao_dia) erro = erro + 1.0_dp
    write(*,'(a,f10.4,a,f10.4)') "  razao R/B dia ", razao_dia, " por do sol ", razao_sol
  end block
  call checar("por do sol finito e mais vermelho que o dia", erro, 0.0_dp)

  if (falhas == 0) then
    write(*,'(a)') "validacao: tudo passou"
  else
    write(*,'(a,i0,a)') "validacao: ", falhas, " falhas"
    stop 1
  end if

contains

  function peso_simpson(i, n) result(w)
    integer, intent(in) :: i, n
    real(dp) :: w
    if (i == 0 .or. i == n) then
      w = 1.0_dp
    else if (mod(i, 2) == 1) then
      w = 4.0_dp
    else
      w = 2.0_dp
    end if
  end function peso_simpson

  subroutine checar(nome, erro_med, tolerancia)
    character(*), intent(in) :: nome
    real(dp), intent(in) :: erro_med, tolerancia
    if (erro_med <= tolerancia) then
      write(*,'(a,a,a,es12.5,a,es10.2,a)') "ok    ", nome, " erro=", erro_med, &
        " tol=", tolerancia, ")"
    else
      write(*,'(a,a,a,es12.5,a,es10.2,a)') "FALHA ", nome, " erro=", erro_med, &
        " tol=", tolerancia, ")"
      falhas = falhas + 1
    end if
  end subroutine checar

  function erro_gradiente(u, v, h, du_exato, dv_exato) result(e)
    real(dp), intent(in) :: u, v, h, du_exato, dv_exato
    real(dp) :: e, vp2, vm2, a, b
    call fbm_grad(u + h, v, 8_c_int64_t, 42_c_int64_t, 11_c_int64_t, 5, vp2, a, b)
    call fbm_grad(u - h, v, 8_c_int64_t, 42_c_int64_t, 11_c_int64_t, 5, vm2, a, b)
    e = abs((vp2 - vm2) / (2.0_dp * h) - du_exato)
    call fbm_grad(u, v + h, 8_c_int64_t, 42_c_int64_t, 11_c_int64_t, 5, vp2, a, b)
    call fbm_grad(u, v - h, 8_c_int64_t, 42_c_int64_t, 11_c_int64_t, 5, vm2, a, b)
    e = max(e, abs((vp2 - vm2) / (2.0_dp * h) - dv_exato))
  end function erro_gradiente

  function erro_altura(u, v, h, du_exato, dv_exato) result(e)
    real(dp), intent(in) :: u, v, h, du_exato, dv_exato
    real(dp) :: e, vp2, vm2, a, b
    call altura_grad(u + h, v, 42_c_int64_t, vp2, a, b)
    call altura_grad(u - h, v, 42_c_int64_t, vm2, a, b)
    e = abs((vp2 - vm2) / (2.0_dp * h) - du_exato)
    call altura_grad(u, v + h, 42_c_int64_t, vp2, a, b)
    call altura_grad(u, v - h, 42_c_int64_t, vm2, a, b)
    e = max(e, abs((vp2 - vm2) / (2.0_dp * h) - dv_exato))
  end function erro_altura

  function erro_agua(u, v, h) result(e)
    real(dp), intent(in) :: u, v, h
    real(dp) :: e, alt, gx, gy, vp2, vm2, a, b
    ! Gradiente da agua e em m/m; diferenca central em u converte por
    ! 1/64 m, lado fisico do dominio declarado no nucleo.
    call agua_campo(u, v, 3.0_dp, 7_c_int64_t, alt, gx, gy)
    call agua_campo(u + h, v, 3.0_dp, 7_c_int64_t, vp2, a, b)
    call agua_campo(u - h, v, 3.0_dp, 7_c_int64_t, vm2, a, b)
    e = abs((vp2 - vm2) / (2.0_dp * h * 64.0_dp) - gx)
    call agua_campo(u, v + h, 3.0_dp, 7_c_int64_t, vp2, a, b)
    call agua_campo(u, v - h, 3.0_dp, 7_c_int64_t, vm2, a, b)
    e = max(e, abs((vp2 - vm2) / (2.0_dp * h * 64.0_dp) - gy))
  end function erro_agua

  function erro_tile_agua() result(e)
    real(dp) :: e, t, a1, a2, gx, gy
    integer :: ii
    e = 0.0_dp
    do ii = 0, 64
      t = real(ii, dp) / 64.0_dp
      call agua_campo(t, 0.0_dp, 3.0_dp, 7_c_int64_t, a1, gx, gy)
      call agua_campo(t, 1.0_dp, 3.0_dp, 7_c_int64_t, a2, gx, gy)
      e = max(e, abs(a1 - a2))
      call agua_campo(0.0_dp, t, 3.0_dp, 7_c_int64_t, a1, gx, gy)
      call agua_campo(1.0_dp, t, 3.0_dp, 7_c_int64_t, a2, gx, gy)
      e = max(e, abs(a1 - a2))
    end do
  end function erro_tile_agua

end program validacao
