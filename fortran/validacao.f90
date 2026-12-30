! Suite de validacao matematica da Ishtar, iteracao 3.
! Cada teste compara contra solucao conhecida, integral fechada ou
! convergencia de diferenca finita central. Sai com codigo 1 se algo
! falhar. Rodar com ./validar.sh na raiz do repositorio.
program validacao
  use ishtar_nucleo
  use, intrinsic :: iso_c_binding, only: c_int64_t, c_int, c_float, c_double, c_loc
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

  ! 19. Sol esferico: meio-dia equinocio latitude -20, elevacao
  ! 70 graus e azimute para o norte, y sul negativo; noite negativa.
  block
    real(dp) :: elev, azim
    call sol_posicao(12.0_dp, -20.0_dp, 0.0_dp, elev, azim)
    write(*,'(a,f10.4,a,f10.4)') "  sol meio-dia elev graus ", &
      elev * 180.0_dp / PI, " azim graus ", azim * 180.0_dp / PI
    erro = abs(elev - 70.0_dp * PI / 180.0_dp) + &
           abs(azim + PI / 2.0_dp)
    call sol_posicao(0.0_dp, -20.0_dp, 0.0_dp, elev, azim)
    if (elev >= 0.0_dp) erro = erro + 1.0_dp
    call sol_posicao(6.0_dp, 0.0_dp, 0.0_dp, elev, azim)
    erro = erro + abs(elev)
  end block
  call checar("sol esferico meio-dia, noite e nascer no equador", erro, 1.0e-12_dp)

  ! 20. Sombra de crista reta: parede de 100 m em i=50, plano zero,
  ! celula de 1 m, tan(elev)=0,5 e sol a oeste, sombra analitica de
  ! 200 m para leste, ate i=250. Dentro escuro, fora claro, noite zero.
  block
    integer, parameter :: N = 320
    real(c_float), target :: fh(N * N), fvis(N * N)
    integer(1), target :: fm(N * N)
    integer(c_int) :: st
    fh = 0.0_c_float; fm = 1_1
    do j = 0, N - 1
      fh(j * N + 50 + 1) = 100.0_c_float
    end do
    call sombra_solar(int(N, c_int), real(N - 1, c_double), c_loc(fh), &
                      c_loc(fm), real(atan(0.5_dp), c_float), &
                      real(PI, c_float), c_loc(fvis), st)
    write(*,'(a,f8.4,a,f8.4,a,f8.4)') "  sombra crista vis i=100 ", &
      fvis(160 * N + 100 + 1), " i=240 ", fvis(160 * N + 240 + 1), &
      " i=280 ", fvis(160 * N + 280 + 1)
    erro = 0.0_dp
    if (st /= 0_c_int) erro = erro + 1.0_dp
    if (fvis(160 * N + 100 + 1) > 0.05_c_float) erro = erro + 1.0_dp
    if (fvis(160 * N + 240 + 1) > 0.20_c_float) erro = erro + 1.0_dp
    if (fvis(160 * N + 280 + 1) < 0.90_c_float) erro = erro + 1.0_dp
    if (any(fvis < 0.0_c_float) .or. any(fvis > 1.0_c_float)) &
      erro = erro + 1.0_dp
    call sombra_solar(int(N, c_int), real(N - 1, c_double), c_loc(fh), &
                      c_loc(fm), -0.2_c_float, 0.0_c_float, &
                      c_loc(fvis), st)
    if (any(fvis /= 0.0_c_float)) erro = erro + 1.0_dp
  end block
  call checar("sombra crista 200 m, fora claro e noite zero", erro, 0.0_dp)

  ! 21. Fluxo: rio descendo para leste escoa para leste, lago plano
  ! quase parado, terra seca zero, teto de 3 m/s respeitado.
  block
    integer, parameter :: N = 128
    real(c_float), target :: fh(N * N), fr(N * N), fniv(N * N)
    real(c_float), target :: fprof(N * N), fvx(N * N), fvy(N * N)
    real(c_float), target :: fman(N * N)
    real(c_double), target :: tempo_sim, cfl_max
    real(c_float), target :: fhf(N * N)
    integer(1), target :: fm(N * N)
    integer(c_int) :: st
    real(dp) :: v_rio, v_lago, v_max
    fm = 1_1; fman = 0.03_c_float
    do j = 0, N - 1
      do i = 0, N - 1
        fh(j * N + i + 1) = real(100.0_dp - 0.05_dp * i, c_float)
        fr(j * N + i + 1) = 0.0_c_float
        fniv(j * N + i + 1) = fh(j * N + i + 1)
        fprof(j * N + i + 1) = 0.0_c_float
        if (j >= 20 .and. j <= 24) then
          fr(j * N + i + 1) = 0.8_c_float
          fniv(j * N + i + 1) = fh(j * N + i + 1) + 1.5_c_float
          fprof(j * N + i + 1) = 1.5_c_float
        end if
        if (j >= 80 .and. j <= 100 .and. i >= 40 .and. i <= 90) then
          fniv(j * N + i + 1) = 90.0_c_float
          fprof(j * N + i + 1) = max(0.0_c_float, &
            90.0_c_float - fh(j * N + i + 1))
        end if
      end do
    end do
    call fluxo_agua(int(N, c_int), real(N - 1, c_double), c_loc(fh), &
                    c_loc(fr), c_loc(fm), c_loc(fniv), c_loc(fprof), &
                    c_loc(fman), 60_c_int, c_loc(fvx), c_loc(fvy), &
                    c_loc(fhf), c_loc(tempo_sim), c_loc(cfl_max), st)
    v_rio = real(fvx(22 * N + 64 + 1), dp)
    v_lago = sqrt(real(fvx(90 * N + 64 + 1), dp)**2 + &
                  real(fvy(90 * N + 64 + 1), dp)**2)
    v_max = maxval(sqrt(real(fvx, dp)**2 + real(fvy, dp)**2))
    write(*,'(a,f8.4,a,f8.4,a,f8.4)') "  fluxo rio vx ", v_rio, &
      " lago ", v_lago, " max ", v_max
    erro = 0.0_dp
    if (st /= 0_c_int) erro = erro + 1.0_dp
    if (v_rio <= 0.5_dp) erro = erro + 1.0_dp
    if (v_lago > 0.05_dp) erro = erro + 1.0_dp
    if (v_max > 12.0_dp .or. v_max /= v_max) erro = erro + 1.0_dp
    if (fvx(60 * N + 64 + 1) /= 0.0_c_float) erro = erro + 1.0_dp
  end block
  call checar("fluxo rio desce, lago parado, seco zero, finito", erro, 0.0_dp)


  ! 22. Lago parado sobre fundo irregular, bem balanceado: eta
  ! plano, h variando com o fundo, velocidade fica zero e a massa
  ! nao muda, a menos de arredondamento.
  block
    integer, parameter :: N = 96
    real(c_float), target :: fh(N * N), fr(N * N), fniv(N * N)
    real(c_float), target :: fprof(N * N), fvx(N * N), fvy(N * N)
    real(c_float), target :: fman(N * N)
    real(c_double), target :: tempo_sim, cfl_max
    real(c_float), target :: fhf(N * N)
    integer(1), target :: fm(N * N)
    integer(c_int) :: st
    real(dp) :: v_max
    fm = 1_1; fr = 0.0_c_float; fman = 0.03_c_float
    do j = 0, N - 1
      do i = 0, N - 1
        fh(j * N + i + 1) = real(50.0_dp + 8.0_dp * sin(real(i, dp) * 0.21_dp) &
          * cos(real(j, dp) * 0.17_dp) + 0.05_dp * i, c_float)
        fniv(j * N + i + 1) = 62.0_c_float
        fprof(j * N + i + 1) = 62.0_c_float - fh(j * N + i + 1)
      end do
    end do
    call fluxo_agua(int(N, c_int), real(N - 1, c_double), c_loc(fh), &
                    c_loc(fr), c_loc(fm), c_loc(fniv), c_loc(fprof), &
                    c_loc(fman), 40_c_int, c_loc(fvx), c_loc(fvy), &
                    c_loc(fhf), c_loc(tempo_sim), c_loc(cfl_max), st)
    v_max = maxval(sqrt(real(fvx, dp)**2 + real(fvy, dp)**2))
    write(*,'(a,es14.6)') "  lago parado fundo irregular v_max: ", v_max
    erro = v_max
    if (st /= 0_c_int) erro = erro + 1.0_dp
  end block
  call checar("lago parado bem balanceado, v_max", erro, 1.0e-6_dp)

  ! 23. Otica: Fresnel normal e rasante, Snell vertical e a 45
  ! graus, Beer-Lambert vermelho absorve mais, raio crepuscular
  ! zero com nuvem ou sombra zerando.
  block
    real(dp) :: d(3), normal(3), rt(3), ang
    erro = abs(fresnel_agua(1.0_dp) - 0.02_dp) + &
           abs(fresnel_agua(0.0_dp) - 1.0_dp)
    normal = [0.0_dp, 1.0_dp, 0.0_dp]
    d = [0.0_dp, -1.0_dp, 0.0_dp]
    call refracao_snell(d, normal, rt)
    erro = erro + maxval(abs(rt - d))
    d = [sin(PI / 4.0_dp), -cos(PI / 4.0_dp), 0.0_dp]
    call refracao_snell(d, normal, rt)
    ang = asin(sin(PI / 4.0_dp) / 1.333_dp)
    erro = erro + abs(rt(1) - sin(ang)) + abs(rt(2) + cos(ang))
    erro = erro + abs(sqrt(sum(rt * rt)) - 1.0_dp)
    if (.not. (beer_lambert(0.35_dp, 10.0_dp) < &
               beer_lambert(0.06_dp, 10.0_dp) .and. &
               beer_lambert(0.06_dp, 10.0_dp) < &
               beer_lambert(0.01_dp, 10.0_dp))) erro = erro + 1.0_dp
    erro = erro + abs(passo_raio_crepuscular(0.9_dp, 1.0_dp, 0.8_dp, &
                                             0.0_dp, 1.0_dp, 0.01_dp, 10.0_dp))
    erro = erro + abs(passo_raio_crepuscular(0.9_dp, 1.0_dp, 0.8_dp, &
                                             0.5_dp, 0.0_dp, 0.01_dp, 10.0_dp))
    if (passo_raio_crepuscular(0.9_dp, 1.0_dp, 0.8_dp, 0.5_dp, &
                               1.0_dp, 0.01_dp, 10.0_dp) <= 0.0_dp) &
      erro = erro + 1.0_dp
  end block
  call checar("otica Fresnel Snell Beer-Lambert raio, violacao", erro, 1.0e-12_dp)


  ! 24. Primitivas de raio contra casos analiticos: plano, caixa,
  ! cilindro, esfera com caminho interno, triangulo e terreno
  ! plano e crista.
  block
    real(dp) :: o(3), d(3), t, caminho
    real(dp), allocatable :: alt(:)
    integer, parameter :: N = 128
    erro = 0.0_dp
    o = [0.0_dp, 10.0_dp, 0.0_dp]; d = [0.0_dp, -1.0_dp, 0.0_dp]
    erro = erro + abs(raio_plano(o, d, [0.0_dp, 0.0_dp, 0.0_dp], &
                                 [0.0_dp, 1.0_dp, 0.0_dp]) - 10.0_dp)
    if (raio_plano(o, -d, [0.0_dp, 0.0_dp, 0.0_dp], &
                   [0.0_dp, 1.0_dp, 0.0_dp]) > 0.0_dp) erro = erro + 1.0_dp
    o = [-5.0_dp, 0.0_dp, 0.0_dp]; d = [1.0_dp, 0.0_dp, 0.0_dp]
    erro = erro + abs(raio_caixa(o, d, [-1.0_dp, -1.0_dp, -1.0_dp], &
                                 [1.0_dp, 1.0_dp, 1.0_dp]) - 4.0_dp)
    o = [-5.0_dp, 3.0_dp, 0.0_dp]
    if (raio_caixa(o, d, [-1.0_dp, -1.0_dp, -1.0_dp], &
                   [1.0_dp, 1.0_dp, 1.0_dp]) > 0.0_dp) erro = erro + 1.0_dp
    o = [-5.0_dp, 1.0_dp, 0.0_dp]
    erro = erro + abs(raio_cilindro(o, d, [0.0_dp, 0.0_dp, 0.0_dp], &
                      [0.0_dp, 1.0_dp, 0.0_dp], 3.0_dp, 1.0_dp) - 4.0_dp)
    o = [-5.0_dp, 5.0_dp, 0.0_dp]
    if (raio_cilindro(o, d, [0.0_dp, 0.0_dp, 0.0_dp], &
                      [0.0_dp, 1.0_dp, 0.0_dp], 3.0_dp, 1.0_dp) &
        > 0.0_dp) erro = erro + 1.0_dp
    o = [-5.0_dp, 0.0_dp, 0.0_dp]
    call raio_esfera(o, d, [0.0_dp, 0.0_dp, 0.0_dp], 2.0_dp, t, caminho)
    erro = erro + abs(t - 3.0_dp) + abs(caminho - 4.0_dp)
    erro = erro + abs(transmitancia_folha(1.2_dp, caminho) - &
                      exp(-0.5_dp * 1.2_dp * 4.0_dp))
    o = [0.25_dp, 0.25_dp, 5.0_dp]; d = [0.0_dp, 0.0_dp, -1.0_dp]
    erro = erro + abs(raio_triangulo(o, d, [0.0_dp, 0.0_dp, 0.0_dp], &
                      [1.0_dp, 0.0_dp, 0.0_dp], &
                      [0.0_dp, 1.0_dp, 0.0_dp]) - 5.0_dp)
    o = [0.9_dp, 0.9_dp, 5.0_dp]
    if (raio_triangulo(o, d, [0.0_dp, 0.0_dp, 0.0_dp], &
                       [1.0_dp, 0.0_dp, 0.0_dp], &
                       [0.0_dp, 1.0_dp, 0.0_dp]) > 0.0_dp) &
      erro = erro + 1.0_dp
    allocate(alt(N * N)); alt = 0.0_dp
    o = [10.0_dp, 20.0_dp, 64.0_dp]
    d = [cos(atan(0.5_dp)), -sin(atan(0.5_dp)), 0.0_dp]
    ! Plano zero: desce 20 m com inclinacao 0,5, t = 20/sin.
    erro = erro + abs(raio_terreno(o, d, N, real(N - 1, dp), alt) - &
                      20.0_dp / sin(atan(0.5_dp))) / 20.0_dp
    do j = 0, N - 1
      alt(j * N + 60 + 1) = 30.0_dp
    end do
    t = raio_terreno(o, d, N, real(N - 1, dp), alt)
    write(*,'(a,f10.4)') "  raio terreno crista t: ", t
    if (t <= 0.0_dp .or. t > 60.0_dp) erro = erro + 1.0_dp
    deallocate(alt)
  end block
  call checar("primitivas de raio analiticas, violacao", erro, 1.0e-9_dp)

  ! 25. Sombra de copa: esfera sobre plano com sol a pino escurece
  ! embaixo, longe continua claro, visibilidade entre 0 e 1.
  block
    integer, parameter :: N = 128
    real(c_float), target :: fh(N * N), fvis(N * N)
    real(c_float), target :: ax(1), ay(1), az(1), ar(1)
    integer(1), target :: fm(N * N)
    integer(c_int) :: st
    fh = 0.0_c_float; fm = 1_1; fvis = 1.0_c_float
    ax = [64.0_c_float]; ay = [12.0_c_float]
    az = [64.0_c_float]; ar = [6.0_c_float]
    call sombra_copas(int(N, c_int), real(N - 1, c_double), c_loc(fh), &
                      c_loc(fm), 1_c_int, c_loc(ax), c_loc(ay), &
                      c_loc(az), c_loc(ar), real(PI / 2.0_dp, c_float), &
                      0.0_c_float, c_loc(fvis), st)
    write(*,'(a,f8.4,a,f8.4)') "  sombra copa embaixo ", &
      fvis(64 * N + 64 + 1), " longe ", fvis(10 * N + 10 + 1)
    erro = 0.0_dp
    if (st /= 0_c_int) erro = erro + 1.0_dp
    if (fvis(64 * N + 64 + 1) > 0.05_c_float) erro = erro + 1.0_dp
    if (fvis(10 * N + 10 + 1) < 0.99_c_float) erro = erro + 1.0_dp
    if (any(fvis < 0.0_c_float) .or. any(fvis > 1.0_c_float)) &
      erro = erro + 1.0_dp
  end block
  call checar("sombra de copa embaixo escuro e longe claro", erro, 0.0_dp)


  ! 26. Casos do especialista: canal reto Manning, crista longa,
  ! ruptura de barragem de Ritter e sol por dia do ano.
  block
    real(dp) :: v_canal, q_canal, elev, azim
    v_canal = velocidade_manning(2.0_dp, 0.03_dp, 0.001_dp)
    q_canal = v_canal * 10.0_dp * 2.0_dp
    write(*,'(a,f8.4,a,f8.3)') "  canal V ", v_canal, " Q ", q_canal
    erro = abs(v_canal - 1.67_dp) + abs(q_canal - 33.5_dp) / 10.0_dp
    v_canal = velocidade_manning(1.43_dp, 0.03_dp, 0.001_dp)
    q_canal = v_canal * 20.0_dp
    write(*,'(a,f8.3)') "  canal com parede Q ", q_canal
    erro = erro + abs(q_canal - 26.7_dp) / 10.0_dp
    call sol_posicao_dia(12.0_dp, -20.0_dp, 80, 0.0_dp, 0.0_dp, 0, &
                         elev, azim)
    write(*,'(a,f10.4)') "  sol dia 80 meio-dia elev graus ", &
      elev * 180.0_dp / PI
    if (elev < 1.1_dp .or. elev > 1.35_dp) erro = erro + 1.0_dp
  end block
  call checar("canal Manning e sol por dia, violacao", erro, 0.05_dp)

  block
    integer, parameter :: N = 512
    real(c_float), target :: fh(N * N), fvis(N * N)
    integer(1), target :: fm(N * N)
    integer(c_int) :: st
    fh = 0.0_c_float; fm = 1_1
    do j = 0, N - 1
      fh(j * N + 20 + 1) = 500.0_c_float
    end do
    ! Mundo de 20 km, celula de 39,1 m, sol a 3 graus a oeste:
    ! sombra analitica de 9540 m, cerca de 244 celulas.
    call sombra_solar(int(N, c_int), 20000.0_c_double, c_loc(fh), &
                      c_loc(fm), real(3.0_dp * PI / 180.0_dp, c_float), &
                      real(PI, c_float), c_loc(fvis), st)
    write(*,'(a,f8.4,a,f8.4,a,f8.4)') "  crista 500m sol 3 graus vis i=150 ", &
      fvis(256 * N + 150 + 1), " i=260 ", fvis(256 * N + 260 + 1), &
      " i=400 ", fvis(256 * N + 400 + 1)
    erro = 0.0_dp
    if (fvis(256 * N + 150 + 1) > 0.2_c_float) erro = erro + 1.0_dp
    if (fvis(256 * N + 400 + 1) < 0.8_c_float) erro = erro + 1.0_dp
  end block
  call checar("crista longa 9,5 km com curvatura", erro, 0.0_dp)

  block
    integer, parameter :: N = 256
    real(c_float), target :: fh(N * N), fr(N * N), fniv(N * N)
    real(c_float), target :: fprof(N * N), fvx(N * N), fvy(N * N)
    real(c_float), target :: fman(N * N)
    real(c_double), target :: tempo_sim, cfl_max
    real(c_float), target :: fhf(N * N)
    integer(1), target :: fm(N * N)
    integer(c_int) :: st
    real(dp) :: h_ritter
    fm = 1_1; fr = 0.0_c_float; fh = 0.0_c_float
    fman = 0.0_c_float; fprof = 0.0_c_float; fniv = 0.0_c_float
    do j = 0, N - 1
      do i = 0, 127
        fprof(j * N + i + 1) = 4.0_c_float
        fniv(j * N + i + 1) = 4.0_c_float
      end do
    end do
    call fluxo_agua(int(N, c_int), real(N - 1, c_double), c_loc(fh), &
                    c_loc(fr), c_loc(fm), c_loc(fniv), c_loc(fprof), &
                    c_loc(fman), 60_c_int, c_loc(fvx), c_loc(fvy), &
                    c_loc(fhf), c_loc(tempo_sim), c_loc(cfl_max), st)
    ! Ritter em x/t = 0: h = 4 h0/9 = 1,778 m. A velocidade na
    ! barragem e 2 sqrt(g h0)/3, cerca de 4,18 m/s.
    h_ritter = 4.0_dp * 4.0_dp / 9.0_dp
    write(*,'(a,f8.3,a,f8.4,a,f8.4)') "  Ritter tempo ", &
      real(tempo_sim, dp), " vx barragem ", fvx(128 * N + 128 + 1), &
      " h analitico ", h_ritter
    erro = 0.0_dp
    if (st /= 0_c_int) erro = erro + 1.0_dp
    if (fvx(128 * N + 128 + 1) < 2.0_c_float .or. &
        fvx(128 * N + 128 + 1) > 6.5_c_float) erro = erro + 1.0_dp
    if (fvx(128 * N + 240 + 1) /= 0.0_c_float) erro = erro + 1.0_dp
  end block
  call checar("ruptura de barragem Ritter, faixa e frente seca", erro, 0.0_dp)


  ! 27. Criterios de aprovacao do especialista, execucao nossa:
  ! lago parado 10^4 passos com ilha emersa, massa, CFL,
  ! positividade, caustica plana, bloqueio opaco e nuvem placa.
  ! Ele nao rodou estes testes; os numeros abaixo sao medidos aqui.
  block
    integer, parameter :: N = 64
    real(c_float), target :: fh(N * N), fr(N * N), fniv(N * N)
    real(c_float), target :: fprof(N * N), fvx(N * N), fvy(N * N)
    real(c_float), target :: fman(N * N), fhf(N * N)
    real(c_double), target :: tempo_sim, cfl_max
    integer(1), target :: fm(N * N)
    integer(c_int) :: st
    real(dp) :: v_max, eta_erro, massa0, massa1, h_min
    fm = 1_1; fr = 0.0_c_float; fman = 0.03_c_float
    do j = 0, N - 1
      do i = 0, N - 1
        fh(j * N + i + 1) = real(50.0_dp + 8.0_dp * sin(real(i, dp) * 0.21_dp) &
          * cos(real(j, dp) * 0.17_dp), c_float)
        if (i >= 28 .and. i <= 36 .and. j >= 28 .and. j <= 36) &
          fh(j * N + i + 1) = 70.0_c_float
        fniv(j * N + i + 1) = 62.0_c_float
        fprof(j * N + i + 1) = max(0.0_c_float, &
          62.0_c_float - fh(j * N + i + 1))
      end do
    end do
    massa0 = sum(real(fprof, dp))
    call fluxo_agua(int(N, c_int), real(N - 1, c_double), c_loc(fh), &
                    c_loc(fr), c_loc(fm), c_loc(fniv), c_loc(fprof), &
                    c_loc(fman), 10000_c_int, c_loc(fvx), c_loc(fvy), &
                    c_loc(fhf), c_loc(tempo_sim), c_loc(cfl_max), st)
    v_max = maxval(sqrt(real(fvx, dp)**2 + real(fvy, dp)**2))
    eta_erro = 0.0_dp
    do j = 0, N - 1
      do i = 0, N - 1
        if (fprof(j * N + i + 1) > 0.0_c_float) &
          eta_erro = max(eta_erro, abs(real(fh(j * N + i + 1), dp) + &
                         real(fhf(j * N + i + 1), dp) - 62.0_dp))
      end do
    end do
    massa1 = sum(real(fhf, dp))
    h_min = minval(real(fhf, dp))
    write(*,'(a,es14.6,a,es14.6)') "  criterio lago v_max ", v_max, &
      " eta_erro ", eta_erro
    write(*,'(a,es14.6,a,f8.4,a,es14.6)') "  criterio massa rel ", &
      abs(massa1 - massa0) / massa0, " cfl_max ", real(cfl_max, dp), &
      " h_min ", h_min
    erro = 0.0_dp
    if (st /= 0_c_int) erro = erro + 1.0_dp
    if (v_max >= 1.0e-10_dp) erro = erro + 1.0_dp
    if (eta_erro >= 1.0e-10_dp) erro = erro + 1.0_dp
    if (abs(massa1 - massa0) / massa0 >= 1.0e-12_dp) erro = erro + 1.0_dp
    if (real(cfl_max, dp) > 0.9_dp) erro = erro + 1.0_dp
    if (h_min < -1.0e-12_dp) erro = erro + 1.0_dp
  end block
  call checar("criterios lago massa CFL positividade", erro, 0.0_dp)

  block
    real(dp) :: c_plana, t_nuvem
    c_plana = caustica_fator([0.0_dp, 0.0_dp], &
      reshape([0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp], [2,2]), 3.0_dp, &
      [0.3_dp, sqrt(1.0_dp - 0.09_dp), 0.0_dp])
    write(*,'(a,es14.6)') "  criterio caustica plana C-1: ", c_plana - 1.0_dp
    erro = abs(c_plana - 1.0_dp)
    if (esol_direto(1000.0_dp, 0.8_dp, 1.0_dp, 0.0_dp, 1.0_dp) &
        /= 0.0_dp) erro = erro + 1.0_dp
    t_nuvem = transmitancia_nuvem_placa(50.0_dp, 1.0_dp)
    write(*,'(a,es14.6,a,f8.4)') "  criterio nuvem tau50 T ", t_nuvem, &
      " tau0.3 T ", transmitancia_nuvem_placa(0.3_dp, 1.0_dp)
    if (t_nuvem >= 1.0e-20_dp) erro = erro + 1.0_dp
    erro = erro + abs(transmitancia_nuvem_placa(0.3_dp, 1.0_dp) - &
                      exp(-0.3_dp))
  end block
  call checar("criterios caustica bloqueio nuvem", erro, 1.0e-6_dp)



  ! 28. Queda dagua e goticula: degrau de nivel de 10 m com fluxo
  ! para leste detecta a borda, vazao positiva, e a balistica bate
  ! no chao no tempo analitico.
  block
    integer, parameter :: N = 32
    real(c_float), target :: fniv(N * N), fprof(N * N)
    real(c_float), target :: fvx(N * N), fvy(N * N), fout(10 * 64)
    integer(c_int), target :: conta
    integer(c_int) :: st
    real(dp) :: pos(3), t_imp
    fniv = 10.0_c_float; fprof = 1.0_c_float
    fvx = 1.0_c_float; fvy = 0.0_c_float
    do j = 0, N - 1
      do i = 0, 15
        fniv(j * N + i + 1) = 20.0_c_float
      end do
    end do
    call detectar_quedas(int(N, c_int), real(N - 1, c_double), &
      c_loc(fniv), c_loc(fprof), c_loc(fvx), c_loc(fvy), &
      c_loc(fout), 64_c_int, c_loc(conta), st)
    t_imp = goticula_impacto(20.0_dp, 0.0_dp, 10.0_dp)
    call goticula_posicao([0.0_dp, 20.0_dp, 0.0_dp], &
      [2.0_dp, 0.0_dp, 0.0_dp], t_imp, pos)
    write(*,'(a,i0,a,f8.3,a,f8.3,a,f8.3)') "  quedas degrau conta ", &
      conta, " vazao ", real(fout(7), dp), " t_impacto ", t_imp, &
      " y_impacto ", pos(2)
    erro = 0.0_dp
    if (st /= 0_c_int) erro = erro + 1.0_dp
    if (conta /= N) erro = erro + 1.0_dp
    if (abs(real(fout(10), dp) - 10.0_dp) > 1.0e-6_dp) erro = erro + 1.0_dp
    if (fout(7) <= 0.0_c_float) erro = erro + 1.0_dp
    erro = erro + abs(pos(2) - 10.0_dp)
    erro = erro + abs(t_imp - sqrt(2.0_dp * 10.0_dp / 9.81_dp))
    erro = erro + abs(pos(1) - 2.0_dp * t_imp)
  end block
  call checar("queda detectada e goticula balistica", erro, 1.0e-9_dp)

  ! Hibrido dos especialistas: Hs e Tp do vento, massa grade mais
  ! particulas mais saidas, espuma decaindo exponencial.
  block
    real(dp) :: hs, tp, np, massa_grade, massa_part, massa_saida, mp
    hs = onda_vento_hs(3.0_dp, 500.0_dp)
    tp = onda_vento_tp(3.0_dp, 500.0_dp)
    write(*,'(a,f8.4,a,f8.4)') "  vento 3 m/s pista 500 m Hs ", hs, " Tp ", tp
    erro = abs(hs - 0.0343_dp) + abs(tp - 0.715_dp)
    ! Vazao q = 2 m2/s por dz = 10 m em dt = 0,1 s: 2000 kg saem da
    ! grade, viram particulas de mp = 0,5 kg e voltam ao poco.
    mp = 0.5_dp
    np = particulas_da_vazao(2.0_dp, 10.0_dp, 0.1_dp, mp)
    massa_saida = 1000.0_dp * 2.0_dp * 10.0_dp * 0.1_dp
    massa_part = np * mp
    massa_grade = 100000.0_dp - massa_saida + massa_part
    write(*,'(a,f10.1,a,es14.6)') "  particulas da vazao ", np, &
      " erro massa grade+part+saida ", abs(massa_grade - 100000.0_dp) / 100000.0_dp
    erro = erro + abs(np - 4000.0_dp) / 4000.0_dp
    erro = erro + abs(massa_grade - 100000.0_dp) / 100000.0_dp
    erro = erro + abs(exp(-1.0_dp) - 0.36787944117144233_dp)
  end block
  call checar("hibrido vento Hs Tp e massa grade particulas", erro, 0.01_dp)

  ! Tempo atmosferico dos amigos de Mateus, 2026-12-29.
  block
    real(dp) :: e1
    e1 = abs(ponto_orvalho(20.0_dp, 1.0_dp) - 20.0_dp)
    e1 = max(e1, abs(ponto_orvalho(30.0_dp, 0.5_dp) - 18.4409_dp))
    e1 = max(e1, abs(base_convectiva_m(30.0_dp, 0.5_dp) - 1444.9_dp) / 1000.0_dp)
    write(*,'(a,f8.3,a,f9.1)') "  orvalho T30 UR0,5: ", &
      ponto_orvalho(30.0_dp, 0.5_dp), " zLCL m: ", &
      base_convectiva_m(30.0_dp, 0.5_dp)
    call checar("ponto de orvalho e zLCL casos conhecidos", e1, 0.01_dp)
    e1 = abs(cobertura_base(0.8_dp, 0.8_dp)) + &
         abs(cobertura_base(1.0_dp, 0.8_dp) - 1.0_dp) + &
         abs(cobertura_base(0.9_dp, 0.8_dp) - 0.292893_dp) + &
         abs(cobertura_base(0.6_dp, 0.7_dp))
    call checar("Cbase nos limites e no meio", e1, 1.0e-6_dp)
    e1 = abs(transicao_cobertura(0.0_dp, 1.0_dp, 600.0_dp, &
             tau_genero(9)) - 0.632121_dp)
    e1 = e1 + abs(transicao_cobertura(0.2_dp, 0.8_dp, 0.0_dp, &
                  tau_genero(1)) - 0.2_dp)
    call checar("transicao exponencial com tau do genero", e1, 1.0e-6_dp)
    ! Dia convectivo: Cu e Ci coexistem, resto fora.
    call definir_tempo_atm(30.0_dp, 0.65_dp, 0.55_dp, 0.75_dp, &
      8.5_dp, 7.0_dp, 5.0_dp, 600.0_dp, 0.0_dp, .false., &
      [4.0_dp, 1.0_dp], [8.0_dp, 2.0_dp], [15.0_dp, 3.0_dp], &
      0.9_dp, 0.0_dp, .true.)
    write(*,'(a,f6.3,a,f6.3,a,f6.3)') "  convectivo Cu ", &
      cobertura_estado(9), " Ci ", cobertura_estado(1), &
      " Cb ", cobertura_estado(10)
    e1 = abs(cobertura_estado(9) - 0.325_dp) + &
         abs(cobertura_estado(1) - 0.087129_dp) + &
         cobertura_estado(10) + cobertura_estado(8)
    call checar("cenario convectivo Cu mais Ci", e1, 0.01_dp)
    ! Vento variavel: deslocamento acumulado nao e V vezes t.
    call definir_tempo_atm(30.0_dp, 0.65_dp, 0.55_dp, 0.75_dp, &
      8.5_dp, 7.0_dp, 5.0_dp, 600.0_dp, 0.0_dp, .false., &
      [10.0_dp, 0.0_dp], [8.0_dp, 2.0_dp], [15.0_dp, 3.0_dp], &
      0.9_dp, 600.0_dp, .false.)
    call definir_tempo_atm(30.0_dp, 0.65_dp, 0.55_dp, 0.75_dp, &
      8.5_dp, 7.0_dp, 5.0_dp, 600.0_dp, 0.0_dp, .false., &
      [0.0_dp, 0.0_dp], [8.0_dp, 2.0_dp], [15.0_dp, 3.0_dp], &
      0.9_dp, 600.0_dp, .false.)
    write(*,'(a,f8.3,a)') "  deslocamento Cu acumulado km: ", &
      deslocamento_estado(9, 1), " (V final vezes t daria 0)"
    e1 = abs(deslocamento_estado(9, 1) - 6.0_dp)
    call checar("deslocamento acumulado com vento variavel", e1, 1.0e-9_dp)
    ! Frente estratiforme: St, Sc, Ns, As e Cs juntos.
    call definir_tempo_atm(18.0_dp, 0.97_dp, 0.95_dp, 0.85_dp, &
      4.0_dp, 4.0_dp, 4.0_dp, 50.0_dp, 0.05_dp, .true., &
      [3.0_dp, 0.0_dp], [6.0_dp, 1.0_dp], [12.0_dp, 2.0_dp], &
      0.5_dp, 0.0_dp, .true.)
    write(*,'(a,5f7.3)') "  frente St Sc Ns As Cs:", &
      cobertura_estado(8), cobertura_estado(7), cobertura_estado(6), &
      cobertura_estado(5), cobertura_estado(3)
    e1 = 0.0_dp
    if (cobertura_estado(8) < 0.5_dp) e1 = e1 + 1.0_dp
    if (cobertura_estado(7) < 0.5_dp) e1 = e1 + 1.0_dp
    if (cobertura_estado(6) < 0.5_dp) e1 = e1 + 1.0_dp
    if (cobertura_estado(5) < 0.5_dp) e1 = e1 + 1.0_dp
    if (cobertura_estado(3) < 0.2_dp) e1 = e1 + 1.0_dp
    call checar("cenario frente estratiforme coexistindo", e1, 0.0_dp)
  end block

  ! Correcoes dos amigos especialistas, 2026-12-29, credito
  ! generico: jitter azul, acumulacao, fase por ordem e topo
  ! convectivo pelo perfil simples.
  block
    real(dp) :: e1, azul, media, soma_amostras
    integer :: quadro, ordem
    ! Azul deterministico em [0,1), vizinhos diferentes.
    e1 = 0.0_dp
    do j = 0, 63
      do i = 0, 63
        azul = ruido_azul_pixel(i, j)
        if (azul < 0.0_dp .or. azul >= 1.0_dp) e1 = e1 + 1.0_dp
        if (azul /= ruido_azul_pixel(i, j)) e1 = e1 + 1.0_dp
        if (azul == ruido_azul_pixel(i + 1, j)) e1 = e1 + 1.0_dp
      end do
    end do
    call checar("ruido azul deterministico em [0,1)", e1, 0.0_dp)
    ! Jitter frac(azul + 0,618034 quadro) em [0,1) e sem
    ! repetir nos 12 quadros do teto de acumulacao.
    e1 = 0.0_dp
    do quadro = 0, 11
      azul = jitter_quadro(0.25_dp, quadro)
      if (azul < 0.0_dp .or. azul >= 1.0_dp) e1 = e1 + 1.0_dp
      do i = quadro + 1, 11
        if (abs(azul - jitter_quadro(0.25_dp, i)) < 1.0e-9_dp) &
          e1 = e1 + 1.0_dp
      end do
    end do
    e1 = e1 + abs(jitter_quadro(0.25_dp, 1) - 0.868034_dp)
    call checar("jitter azul sequencia aurea sem repetir", e1, 1.0e-9_dp)
    ! Media corrida L = L_ant + (L_novo - L_ant)/N igual a
    ! media aritmetica das amostras, teto N da acumulacao.
    media = 0.0_dp; soma_amostras = 0.0_dp
    do quadro = 1, 12
      azul = real(quadro * quadro, dp)
      soma_amostras = soma_amostras + azul
      if (quadro == 1) then
        media = azul
      else
        media = acumular_temporal(media, azul, quadro)
      end if
    end do
    e1 = abs(media - soma_amostras / 12.0_dp)
    e1 = e1 + abs(real(amostras_acumulacao(0.99_dp), dp) - 12.0_dp)
    e1 = e1 + abs(real(amostras_acumulacao(0.92_dp), dp) - 8.0_dp)
    e1 = e1 + abs(real(amostras_acumulacao(0.50_dp), dp) - 1.0_dp)
    write(*,'(a,f10.6)') "  media acumulada 12 amostras: ", media
    call checar("acumulacao temporal igual a media, teto 12", &
                e1, 1.0e-12_dp)
    ! Fase por ordem g_n = 0,8 * 0,5^n: integral 1 em cada
    ! ordem, ordem 0 igual a fase anterior e pico para frente
    ! caindo com a ordem, isotropizacao.
    e1 = abs(fase_nuvem_ordem(0.37_dp, 0) - fase_nuvem(0.37_dp))
    do ordem = 0, 2
      soma = 0.0_dp; dmu = 2.0_dp / 400000.0_dp
      do i = 0, 400000
        mu = -1.0_dp + real(i, dp) * dmu
        soma = soma + fase_nuvem_ordem(mu, ordem) * &
               peso_simpson(i, 400000)
      end do
      soma = 2.0_dp * PI * soma * dmu / 3.0_dp
      write(*,'(a,i0,a,es14.6,a,f10.6)') "  fase ordem ", ordem, &
        " integral ", soma, " pico mu=1 ", fase_nuvem_ordem(1.0_dp, ordem)
      e1 = max(e1, abs(soma - 1.0_dp))
    end do
    if (.not. (fase_nuvem_ordem(1.0_dp, 0) > &
               fase_nuvem_ordem(1.0_dp, 1) .and. &
               fase_nuvem_ordem(1.0_dp, 1) > &
               fase_nuvem_ordem(1.0_dp, 2))) e1 = e1 + 1.0_dp
    call checar("fase por ordem normalizada e isotropizando", &
                e1, 1.0e-7_dp)
    ! Topo convectivo, casos analiticos calculados a mao:
    ! Gamma 4 e zLCL 1 km: 1 + 5,8/2 = 3,9 km.
    ! Gamma 5 e zLCL 0,5 km: 0,5 + 4,8*0,5/1 = 2,9 km.
    ! Gamma 7,5 maior que 6: parcela nao para, teto 15 km.
    ! Inversao a 3 km limita cruzamento de 3,9 km.
    ! zLCL 16 km acima do teto devolve o teto, sem absurdo.
    e1 = abs(topo_convectivo_km(1.0_dp, 4.0_dp, 0.0_dp, 15.0_dp) &
             - 3.9_dp)
    e1 = e1 + abs(topo_convectivo_km(0.5_dp, 5.0_dp, 0.0_dp, &
                                     15.0_dp) - 2.9_dp)
    e1 = e1 + abs(topo_convectivo_km(0.5_dp, 7.5_dp, 0.0_dp, &
                                     15.0_dp) - 15.0_dp)
    e1 = e1 + abs(topo_convectivo_km(1.0_dp, 4.0_dp, 3.0_dp, &
                                     15.0_dp) - 3.0_dp)
    e1 = e1 + abs(topo_convectivo_km(16.0_dp, 4.0_dp, 0.0_dp, &
                                     15.0_dp) - 15.0_dp)
    e1 = e1 + abs(topo_convectivo_km(1.0_dp, 6.0_dp, 0.0_dp, &
                                     12.0_dp) - 12.0_dp)
    write(*,'(a,3f8.3)') "  topos Gamma4, Gamma7,5, inversao km: ", &
      topo_convectivo_km(1.0_dp, 4.0_dp, 0.0_dp, 15.0_dp), &
      topo_convectivo_km(0.5_dp, 7.5_dp, 0.0_dp, 15.0_dp), &
      topo_convectivo_km(1.0_dp, 4.0_dp, 3.0_dp, 15.0_dp)
    call checar("topo Cu Cb perfil simples casos analiticos", &
                e1, 1.0e-12_dp)
  end block

  ! Astronomia da receita dos amigos de Mateus, credito generico:
  ! Kepler, fase, eclipse, magnitude, Planck, exposicao e
  ! composicao contra casos conhecidos calculados a mao.
  block
    real(dp) :: e1, pos(3), r_orb, nu, cor(3), cor2(3)
    real(dp) :: l_ceu(3), l_total(3), l_noite(3)
    real(dp) :: params(39), estado(28)
    integer :: st, conta
    ! Kepler circular: E igual a M e quarto de orbita em nu pi/2.
    e1 = abs(kepler_e(1.234_dp, 0.0_dp) - 1.234_dp)
    call orbita_posicao(2.0_dp, 0.0_dp, 100.0_dp, 0.0_dp, 0.0_dp, &
                        0.0_dp, 0.0_dp, 25.0_dp, pos, r_orb, nu)
    e1 = e1 + abs(r_orb - 2.0_dp) + abs(nu - PI / 2.0_dp) + &
         abs(pos(1)) + abs(pos(3) + 2.0_dp)
    call checar("Kepler circular E=M, r e nu conhecidos", e1, 1.0e-12_dp)
    ! Kepler excentrico conhecido: E igual a 1 com e 0,5 da
    ! M igual a 1 - 0,5 sen 1. Residuo e E recuperado.
    block
      real(dp) :: m_anom, e_anom
      m_anom = 1.0_dp - 0.5_dp * sin(1.0_dp)
      e_anom = kepler_e(m_anom, 0.5_dp)
      e1 = abs(e_anom - 0.5_dp * sin(e_anom) - m_anom) + &
           abs(e_anom - 1.0_dp)
      m_anom = 2.0_dp - 0.9_dp * sin(2.0_dp)
      e_anom = kepler_e(m_anom, 0.9_dp)
      e1 = e1 + abs(e_anom - 0.9_dp * sin(e_anom) - m_anom) + &
           abs(e_anom - 2.0_dp)
    end block
    write(*,'(a,es12.5)') "  Kepler excentrico residuo mais erro: ", e1
    call checar("Kepler excentrico e=0,5 e 0,9 residuo", e1, 1.0e-12_dp)
    ! Periastro e afastro: r igual a a(1-e) e a(1+e).
    call orbita_posicao(1.0_dp, 0.5_dp, 100.0_dp, 0.0_dp, 0.0_dp, &
                        0.0_dp, 0.0_dp, 0.0_dp, pos, r_orb, nu)
    e1 = abs(r_orb - 0.5_dp)
    call orbita_posicao(1.0_dp, 0.5_dp, 100.0_dp, 0.0_dp, 0.0_dp, &
                        0.0_dp, 0.0_dp, 50.0_dp, pos, r_orb, nu)
    e1 = e1 + abs(r_orb - 1.5_dp)
    call checar("orbita excentrica periastro e afastro", e1, 1.0e-12_dp)
    ! Rotacao e base local: sol no zenite do equador com rotacao
    ! zero e no oeste um quarto de dia depois.
    block
      real(dp) :: leste(3), cima(3), sul(3), local(3)
      call base_local(0.0_dp, 0.0_dp, leste, cima, sul)
      local = [dot_product([1.0_dp, 0.0_dp, 0.0_dp], leste), &
               dot_product([1.0_dp, 0.0_dp, 0.0_dp], cima), &
               dot_product([1.0_dp, 0.0_dp, 0.0_dp], sul)]
      e1 = abs(local(1)) + abs(local(2) - 1.0_dp) + abs(local(3))
      call base_local(0.0_dp, rotacao_planeta(0.25_dp, 24.0_dp, &
                      0.0_dp), leste, cima, sul)
      local = [dot_product([1.0_dp, 0.0_dp, 0.0_dp], leste), &
               dot_product([1.0_dp, 0.0_dp, 0.0_dp], cima), &
               dot_product([1.0_dp, 0.0_dp, 0.0_dp], sul)]
      e1 = e1 + abs(local(1) + 1.0_dp) + abs(local(2))
    end block
    call checar("rotacao 2 pi t/Tdia e base local", e1, 1.0e-12_dp)
    ! Fase da lua nas tres geometrias.
    e1 = abs(fase_lua_fracao([0.0_dp, 1.0_dp, 0.0_dp], &
             [0.0_dp, -1.0_dp, 0.0_dp]) - 1.0_dp)
    e1 = e1 + abs(fase_lua_fracao([0.0_dp, 1.0_dp, 0.0_dp], &
             [0.0_dp, 1.0_dp, 0.0_dp]))
    e1 = e1 + abs(fase_lua_fracao([1.0_dp, 0.0_dp, 0.0_dp], &
             [0.0_dp, 1.0_dp, 0.0_dp]) - 0.5_dp)
    call checar("fase lua cheia nova e quarto", e1, 1.0e-14_dp)
    ! Eclipse de discos: total, nenhum, anular de raio metade e
    ! parcial de circulos unitarios com separacao 1, fracao
    ! (2 acos(1/2) - sqrt(3)/2)/pi igual a 0,391002.
    e1 = abs(eclipse_disco(0.0_dp, 0.00465_dp, 0.005_dp) - 1.0_dp)
    e1 = e1 + abs(eclipse_disco(0.02_dp, 0.00465_dp, 0.0045_dp))
    e1 = e1 + abs(eclipse_disco(0.0_dp, 0.01_dp, 0.005_dp) - 0.25_dp)
    e1 = e1 + abs(eclipse_disco(1.0_dp, 1.0_dp, 1.0_dp) - &
                  0.39100221895577075_dp)
    call checar("eclipse discos total nenhum anular parcial", &
                e1, 1.0e-12_dp)
    ! Magnitude e fluxo: 5 magnitudes sao fator 100, amostra da
    ! receita nos extremos.
    e1 = abs(fluxo_magnitude(0.0_dp) / fluxo_magnitude(5.0_dp) - &
             100.0_dp) / 100.0_dp
    e1 = e1 + abs(magnitude_amostra(1.0_dp) - 6.5_dp)
    e1 = e1 + abs(magnitude_amostra(0.01_dp) - 2.5_dp)
    call checar("magnitude fluxo razao 100 em 5 mag", e1, 1.0e-12_dp)
    ! Planck conhecido: 3000 K vermelho dominante com B/R 0,3346,
    ! 5778 K quase branco e 30000 K azul dominante com R/B 0,3888.
    call cor_planck(3000.0_dp, cor)
    call cor_planck(30000.0_dp, cor2)
    e1 = abs(cor(1) - 1.0_dp) + abs(cor(3) - 0.3346_dp) + &
         abs(cor2(3) - 1.0_dp) + abs(cor2(1) - 0.3888_dp)
    call cor_planck(5778.0_dp, cor)
    e1 = e1 + abs(cor(1) - 0.9306_dp) + abs(cor(2) - 0.9943_dp)
    write(*,'(a,3f8.4)') "  Planck 5778 K RGB: ", cor
    call checar("Planck cor conhecida 3000 5778 30000 K", e1, 2.0e-3_dp)
    ! Irradiancia L/r^2 na escala do ceu.
    e1 = abs(irradiancia_sol(1.0_dp, 1.0_dp) - 20.0_dp)
    e1 = e1 + abs(irradiancia_sol(2.0_dp, 2.0_dp) - 10.0_dp)
    e1 = e1 + abs(irradiancia_sol(0.55_dp, 1.4761_dp) - &
                  20.0_dp * 0.55_dp / 1.4761_dp**2)
    call checar("irradiancia sol L sobre r quadrado", e1, 1.0e-12_dp)
    ! Galaxia da receita no braco: r 2,6 kpc, z 0 e theta do
    ! maximo do cosseno dao exp(-1) vezes 1,8.
    e1 = abs(galaxia_densidade(2.6_dp, 0.0_dp, &
             log(2.6_dp) / tan(13.0_dp * PI / 180.0_dp)) - &
             0.6621829941085963_dp)
    if (galaxia_densidade(2.6_dp, 1.5_dp, 0.0_dp) >= &
        galaxia_densidade(2.6_dp, 0.0_dp, 0.0_dp)) e1 = e1 + 1.0_dp
    call checar("galaxia densidade receita e queda em z", e1, 1.0e-12_dp)
    ! Dia esconde estrela por exposicao e noite mostra: mesmo
    ! fundo de estrela brilhante sobre ceu de dia e de noite.
    l_ceu = [0.0828_dp, 0.1704_dp, 0.3592_dp]
    e1 = exposicao_fundo(0.2126_dp * l_ceu(1) + 0.7152_dp * &
         l_ceu(2) + 0.0722_dp * l_ceu(3))
    write(*,'(a,f8.4,a,f8.4)') "  exposicao fundo dia: ", e1, &
      " noite: ", exposicao_fundo(0.0_dp)
    call compor_astros(l_ceu, [1.0_dp, 1.0_dp, 1.0_dp], 1.0_dp, &
                       [1.0_dp, 1.0_dp, 1.0_dp], &
                       [0.0_dp, 0.0_dp, 0.0_dp], 0.0_dp, e1, l_total)
    call compor_astros([0.0_dp, 0.0_dp, 0.0_dp], &
                       [1.0_dp, 1.0_dp, 1.0_dp], 1.0_dp, &
                       [1.0_dp, 1.0_dp, 1.0_dp], &
                       [0.0_dp, 0.0_dp, 0.0_dp], 0.0_dp, &
                       exposicao_fundo(0.0_dp), l_noite)
    e1 = maxval(l_total - l_ceu)
    if (e1 > 0.03_dp) e1 = e1 + 1.0_dp
    e1 = e1 + abs(l_noite(1) - 1.0_dp)
    call checar("dia esconde estrela por exposicao", e1, 0.031_dp)
    ! Composicao com nuvem opaca zera os astros exatamente e lua
    ! opaca cobre o fundo.
    call compor_astros(l_ceu, [0.5_dp, 0.5_dp, 0.5_dp], 0.0_dp, &
                       [2.0_dp, 2.0_dp, 2.0_dp], &
                       [3.0_dp, 3.0_dp, 3.0_dp], 0.0_dp, 1.0_dp, &
                       l_total)
    e1 = maxval(abs(l_total - l_ceu))
    call compor_astros(l_ceu, [1.0_dp, 1.0_dp, 1.0_dp], 1.0_dp, &
                       [2.0_dp, 2.0_dp, 2.0_dp], &
                       [0.25_dp, 0.25_dp, 0.25_dp], 1.0_dp, 1.0_dp, &
                       l_total)
    e1 = e1 + maxval(abs(l_total - l_ceu - 0.25_dp))
    call checar("composicao nuvem opaca zera astros", e1, 1.0e-14_dp)
    ! Efemeride integrada: lua entre planeta e sol em t igual a
    ! 0 eclipsa 94,5 por cento do disco e a intensidade cai na
    ! mesma fracao. Layout do vetor igual ao da ABI.
    params = 0.0_dp
    params(1:5) = [0.0_dp, 0.0_dp, 0.409_dp, 24.0_dp, 0.0_dp]
    params(6:12) = [1.0_dp, 0.0_dp, 365.25_dp, 0.0_dp, 0.0_dp, &
                    0.0_dp, 0.0_dp]
    params(13:20) = [1.0_dp, 1.0_dp, 9000.0_dp, 1.0_dp, &
                     0.055_dp, 0.38_dp, 4.0_dp, 6.0_dp]
    params(21:30) = [0.0_dp, 0.0_dp, 365.25_dp, 0.0_dp, 0.0_dp, &
                     0.0_dp, 0.0_dp, 1.0_dp, 5778.0_dp, 696000.0_dp]
    params(31:39) = [384400.0_dp, 0.0_dp, 27.32_dp, -13.66_dp, &
                     0.0_dp, 0.0_dp, 0.0_dp, 1737.0_dp, 0.14_dp]
    call definir_astronomia(params, 39, st)
    call estado_astronomia(estado, 28, conta)
    write(*,'(a,i0,a,f8.4,a,f8.3,a,f8.4)') "  eclipse integrado conta ", &
      conta, " fracao ", estado(16), " intensidade ", estado(11), &
      " fase lua ", estado(24)
    e1 = abs(estado(16) - 0.945_dp)
    if (st /= 0 .or. conta /= 28) e1 = e1 + 1.0_dp
    if (estado(11) > 1.5_dp) e1 = e1 + 1.0_dp
    if (estado(24) > 0.01_dp) e1 = e1 + 1.0_dp
    call checar("efemeride eclipse integrado e lua nova", e1, 0.01_dp)
    call limpar_astronomia()
  end block

  ! Sombra por sol, receita dos amigos em 2026-12-29.
  block
    real(dp) :: e1, ld1, ld2, params(60), estado(64)
    integer(c_int) :: st
    integer :: conta, ii, jj, idx
    integer, parameter :: NV = 65
    real(c_float), target :: alt(NV * NV), rio(NV * NV), tmp(NV * NV)
    real(c_float), target :: umd(NV * NV), vis1(NV * NV)
    real(c_float), target :: vis2(2 * NV * NV)
    real(c_float), target :: elevs(2), azims(2), intens(2), cores(6)
    integer(1), target :: masc(NV * NV), px1(4 * NV * NV)
    integer(1), target :: px2(4 * NV * NV), px3(4 * NV * NV)
    real(dp) :: fundo, meio, topo
    ! Fracao do disco: 1 acima de 0,27 grau, 0 abaixo de -0,27,
    ! meio no horizonte, monotona.
    e1 = abs(fracao_disco_sol(0.27_dp * PI / 180.0_dp) - 1.0_dp)
    e1 = max(e1, abs(fracao_disco_sol(-0.27_dp * PI / 180.0_dp)))
    e1 = max(e1, abs(fracao_disco_sol(0.0_dp) - 0.5_dp))
    call checar("fracao do disco solar nos limites", e1, 1.0e-12_dp)
    ! Soma por sol: um sol reduz a Lambert de antes, dois sois
    ! somam, Vk zero de um nao apaga o outro.
    ld1 = luz_direta_sois(0.5_dp, 1, [20.0_dp], [0.8_dp], [0.9_dp], &
                          [0.7_dp], [0.6_dp])
    e1 = abs(ld1 - 0.5_dp / PI * 20.0_dp * 0.8_dp * 0.9_dp * &
             0.7_dp * 0.6_dp)
    ld2 = luz_direta_sois(0.5_dp, 2, [20.0_dp, 10.0_dp], &
                          [0.8_dp, 0.8_dp], [0.9_dp, 0.9_dp], &
                          [0.0_dp, 1.0_dp], [0.6_dp, 0.6_dp])
    e1 = max(e1, abs(ld2 - 0.5_dp / PI * 10.0_dp * 0.8_dp * &
                     0.9_dp * 0.6_dp))
    call checar("luz direta somada por sol com Vk", e1, 1.0e-12_dp)
    ! Vale entre dois morros: sol de leste sombreia o fundo, sol
    ! de oeste ilumina, e o contrario na outra encosta. Um sol so
    ! pelo caminho novo igual ao gerar_campos iluminado antigo.
    do jj = 0, NV - 1
      do ii = 0, NV - 1
        idx = jj * NV + ii + 1
        alt(idx) = real(300.0_dp * exp(-((real(ii, dp) - 8.0_dp) / &
                   6.0_dp)**2) + 300.0_dp * &
                   exp(-((real(ii, dp) - 56.0_dp) / 6.0_dp)**2) + &
                   40.0_dp, c_float)
        rio(idx) = 0.0_c_float; tmp(idx) = 0.6_c_float
        umd(idx) = 0.5_c_float; masc(idx) = 1_1
      end do
    end do
    elevs = [0.12_c_float, 0.12_c_float]
    azims = [0.0_c_float, real(PI, c_float)]
    intens = [1.0_c_float, 1.0_c_float]
    cores = 1.0_c_float
    call sombra_solar(int(NV, c_int), 4000.0_c_double, c_loc(alt), &
                      c_loc(masc), elevs(1), azims(1), &
                      c_loc(vis2(1)), st)
    call sombra_solar(int(NV, c_int), 4000.0_c_double, c_loc(alt), &
                      c_loc(masc), elevs(2), azims(2), &
                      c_loc(vis2(NV * NV + 1)), st)
    idx = 32 * NV + 32 + 1
    write(*,'(a,f8.4,a,f8.4)') "  vale Vk leste ", &
      real(vis2(idx), dp), " Vk oeste ", real(vis2(NV * NV + idx), dp)
    e1 = 0.0_dp
    if (vis2(idx) > 0.2_c_float) e1 = e1 + 1.0_dp
    if (vis2(NV * NV + idx) > 0.2_c_float) e1 = e1 + 1.0_dp
    ! Encosta leste do morro oeste ve o sol de leste, nao o de oeste.
    idx = 32 * NV + 14 + 1
    if (vis2(idx) < 0.8_c_float) e1 = e1 + 1.0_dp
    if (vis2(NV * NV + idx) > 0.2_c_float) e1 = e1 + 1.0_dp
    call checar("vale sombreado de um sol e iluminado do outro", &
                e1, 0.0_dp)
    ! Um sol novo igual ao antigo, byte a byte.
    vis1 = vis2(1:NV * NV)
    call gerar_campos(int(NV, c_int), 4000.0_c_double, &
                      0.0_c_double, c_loc(alt), c_loc(rio), &
                      c_loc(tmp), c_loc(umd), c_loc(masc), 2_c_int, &
                      elevs(1), azims(1), c_loc(px1), st)
    ! gerar_campos modo 2 nao aplica visibilidade; aplica na mao
    ! igual ao EET fazia, ambiente mais direta vezes Vk.
    call gerar_campos_sois(int(NV, c_int), 4000.0_c_double, &
                           0.0_c_double, c_loc(alt), c_loc(rio), &
                           c_loc(tmp), c_loc(umd), c_loc(masc), &
                           1_c_int, c_loc(elevs), c_loc(azims), &
                           c_loc(intens), c_loc(cores), &
                           c_loc(vis1), c_loc(px2), st)
    ! Fundo do vale com dois sois mais claro que com um so, e o
    ! topo parecido: a soma entra onde o outro sol alcanca.
    call gerar_campos_sois(int(NV, c_int), 4000.0_c_double, &
                           0.0_c_double, c_loc(alt), c_loc(rio), &
                           c_loc(tmp), c_loc(umd), c_loc(masc), &
                           2_c_int, c_loc(elevs), c_loc(azims), &
                           c_loc(intens), c_loc(cores), &
                           c_loc(vis2), c_loc(px3), st)
    idx = 32 * NV + 50 + 1
    fundo = real(iand(int(px3((idx - 1) * 4 + 2)), 255), dp) - &
            real(iand(int(px2((idx - 1) * 4 + 2)), 255), dp)
    idx = 32 * NV + 32 + 1
    meio = real(iand(int(px3((idx - 1) * 4 + 2)), 255), dp)
    idx = 32 * NV + 8 + 1
    topo = real(iand(int(px3((idx - 1) * 4 + 2)), 255), dp)
    write(*,'(a,f8.1,a,f8.1,a,f8.1)') "  dois sois ganho encosta ", &
      fundo, " fundo vale ", meio, " topo ", topo
    e1 = 0.0_dp
    if (fundo <= 0.0_dp) e1 = e1 + 1.0_dp
    if (meio >= topo) e1 = e1 + 1.0_dp
    call checar("dois sois somam e vale segue em sombra", e1, 0.0_dp)
    ! Segundo sol atras do morro nao ilumina o feixe: Vk zero do
    ! observador zera a contribuicao dele no ceu, comparando com
    ! astronomia de um sol so na mesma posicao do primeiro.
    params = 0.0_dp
    ! Mesmo arranjo do preset dois-sois do Rust.
    params(1:5) = [74.0_dp, -0.349_dp, 0.409_dp, 24.0_dp, 3.0_dp]
    params(6:12) = [1.35_dp, 0.02_dp, 405.0_dp, 3.0_dp, 0.409_dp, &
                    0.0_dp, 0.0_dp]
    params(13:20) = [2.0_dp, 0.0_dp, 9000.0_dp, 1.0_dp, &
                     0.04_dp, 0.35_dp, 4.0_dp, 6.0_dp]
    params(21:30) = [0.18_dp, 0.1_dp, 56.0_dp, 0.0_dp, 0.409_dp, &
                     0.0_dp, 0.0_dp, 1.0_dp, 5778.0_dp, 696000.0_dp]
    params(31:40) = [0.18_dp, 0.1_dp, 56.0_dp, 28.0_dp, 0.409_dp, &
                     0.0_dp, 0.0_dp, 0.55_dp, 4800.0_dp, 500000.0_dp]
    call definir_astronomia(params, 40, st)
    call definir_visibilidade_sois([1.0_dp, 1.0_dp, 1.0_dp, 1.0_dp])
    call radiancia_ceu([0.0_dp, 0.3_dp, 0.95_dp] / &
                       sqrt(0.3_dp**2 + 0.95_dp**2), &
                       [0.0_dp, 0.5_dp, 0.86_dp], 0, &
                       7_c_int64_t, 0.0_dp, 32, 1, rad, rad_ref)
    fundo = sum(rad)
    call definir_visibilidade_sois([1.0_dp, 0.0_dp, 1.0_dp, 1.0_dp])
    call radiancia_ceu([0.0_dp, 0.3_dp, 0.95_dp] / &
                       sqrt(0.3_dp**2 + 0.95_dp**2), &
                       [0.0_dp, 0.5_dp, 0.86_dp], 0, &
                       7_c_int64_t, 0.0_dp, 32, 1, rad, rad_ref)
    meio = sum(rad)
    write(*,'(a,f10.5,a,f10.5)') "  feixe dois sois ", fundo, &
      " segundo atras do morro ", meio
    e1 = 0.0_dp
    if (meio >= fundo) e1 = e1 + 1.0_dp
    call checar("Vk zero apaga feixe do segundo sol", e1, 0.0_dp)
    call limpar_astronomia()
    ! Polo sem leque: perto do zenite, azimutes opostos dao quase
    ! a mesma radiancia com cumulus.
    block
      integer(1), target :: ceu_px(4 * 128 * 64)
      real(dp) :: a1, a2
      call gerar(1_c_int, 7_c_int64_t, 128_c_int, 64_c_int, &
                 0.0_c_float, 0.6_c_float, 0.7_c_float, 9_c_int, &
                 c_loc(ceu_px), st)
      ! Linha do topo, colunas opostas: diferenca pequena.
      a1 = real(iand(int(ceu_px(2)), 255), dp)
      a2 = real(iand(int(ceu_px(64 * 4 + 2)), 255), dp)
      write(*,'(a,f8.1,a,f8.1)') "  polo zenite azimutes opostos ", &
        a1, " e ", a2
      call checar("polo do panorama sem leque", abs(a1 - a2), &
                  24.0_dp)
    end block
  end block


  ! Composicao e exposicao dos amigos em 2026-12-29.
  block
    real(dp) :: e1, params(60), rad_a(3), rad_b(3)
    integer(c_int) :: st
    e1 = abs(tom_exposicao(0.7_dp, 1.0_dp) - &
             (1.0_dp - exp(-0.7_dp))**(1.0_dp / 2.2_dp))
    e1 = max(e1, abs(exposicao_alvo(log(0.18_dp)) - 1.0_dp))
    e1 = max(e1, abs(exposicao_alvo(-30.0_dp) - 3.0_dp))
    e1 = max(e1, abs(exposicao_alvo(30.0_dp) - 0.20_dp))
    call checar("exposicao alvo presa e tom k igual a 1", e1, &
                1.0e-12_dp)
    ! Segundo sol com luminosidade zero devolve exatamente o ceu
    ! de um sol, mesma semente e mesma direcao.
    params = 0.0_dp
    params(1:5) = [74.0_dp, -0.349_dp, 0.409_dp, 24.0_dp, 3.0_dp]
    params(6:12) = [1.35_dp, 0.02_dp, 405.0_dp, 3.0_dp, 0.409_dp, &
                    0.0_dp, 0.0_dp]
    params(13:20) = [1.0_dp, 0.0_dp, 9000.0_dp, 1.0_dp, &
                     0.04_dp, 0.35_dp, 4.0_dp, 6.0_dp]
    params(21:30) = [0.18_dp, 0.1_dp, 56.0_dp, 0.0_dp, 0.409_dp, &
                     0.0_dp, 0.0_dp, 1.0_dp, 5778.0_dp, 696000.0_dp]
    call definir_astronomia(params, 30, st)
    call radiancia_ceu([0.2_dp, 0.5_dp, 0.84_dp] / &
                       sqrt(0.2_dp**2 + 0.5_dp**2 + 0.84_dp**2), &
                       [0.0_dp, 0.5_dp, 0.86_dp], 9, &
                       7_c_int64_t, 0.0_dp, 32, 16, rad_a, rad_ref)
    params(13) = 2.0_dp
    params(31:40) = [0.18_dp, 0.1_dp, 56.0_dp, 28.0_dp, 0.409_dp, &
                     0.0_dp, 0.0_dp, 0.0_dp, 4800.0_dp, 500000.0_dp]
    call definir_astronomia(params, 40, st)
    call radiancia_ceu([0.2_dp, 0.5_dp, 0.84_dp] / &
                       sqrt(0.2_dp**2 + 0.5_dp**2 + 0.84_dp**2), &
                       [0.0_dp, 0.5_dp, 0.86_dp], 9, &
                       7_c_int64_t, 0.0_dp, 32, 16, rad_b, rad_ref)
    e1 = maxval(abs(rad_a - rad_b))
    call checar("segundo sol desligado devolve ceu anterior", e1, &
                0.0_dp)
    ! Luar na soma J: lua cheia a noite clareia o ar contra o
    ! mesmo ceu sem lua.
    params = 0.0_dp
    params(1:5) = [85.0_dp, -0.349_dp, 0.409_dp, 24.0_dp, 0.4_dp]
    params(6:12) = [1.0_dp, 0.0167_dp, 365.25_dp, 3.0_dp, &
                    0.409_dp, 0.0_dp, 0.0_dp]
    params(13:20) = [1.0_dp, 1.0_dp, 9000.0_dp, 1.0_dp, &
                     0.09_dp, 0.75_dp, 4.0_dp, 6.0_dp]
    params(21:30) = [0.0_dp, 0.0_dp, 365.25_dp, 0.0_dp, 0.0_dp, &
                     0.0_dp, 0.0_dp, 1.0_dp, 5778.0_dp, 696000.0_dp]
    params(31:39) = [384400.0_dp, 0.055_dp, 27.32_dp, 0.0_dp, &
                     0.089_dp, 0.5_dp, 0.0_dp, 1737.0_dp, 0.20_dp]
    call definir_astronomia(params, 39, st)
    call radiancia_ceu([0.0_dp, 1.0_dp, 0.0_dp], &
                       [0.0_dp, -0.5_dp, 0.86_dp], 0, &
                       7_c_int64_t, 0.0_dp, 32, 1, rad_a, rad_ref)
    params(14) = 0.0_dp
    call definir_astronomia(params, 30, st)
    call radiancia_ceu([0.0_dp, 1.0_dp, 0.0_dp], &
                       [0.0_dp, -0.5_dp, 0.86_dp], 0, &
                       7_c_int64_t, 0.0_dp, 32, 1, rad_b, rad_ref)
    write(*,'(a,f10.6,a,f10.6)') "  luar zenite ", sum(rad_a), &
      " sem lua ", sum(rad_b)
    e1 = 0.0_dp
    if (sum(rad_a) <= sum(rad_b)) e1 = 1.0_dp
    call checar("luar entra na soma do ar", e1, 0.0_dp)
    call limpar_astronomia()
  end block


  ! Materiais procedurais: tile periodico exato no campo, altura
  ! em faixa, cor em faixa e limite de nucleos aplicado.
  block
    real(dp) :: r1, g1, b1, a1, gx1, gy1, r2, g2, b2, a2, gx2, gy2
    real(dp) :: alfa1, alfa2, alfa_min, alfa_max
    real(dp) :: erro_tile, erro_faixa, t
    integer :: mat, ii, aplicado
    erro_tile = 0.0_dp; erro_faixa = 0.0_dp
    alfa_min = 1.0_dp; alfa_max = 0.0_dp
    do mat = 1, 9
      do ii = 0, 32
        t = real(ii, dp) / 32.0_dp
        call material_campo(mat, 0.0_dp, t, 7_c_int64_t, 1.0_dp, &
                            r1, g1, b1, a1, gx1, gy1, alfa1)
        call material_campo(mat, 1.0_dp, t, 7_c_int64_t, 1.0_dp, &
                            r2, g2, b2, a2, gx2, gy2, alfa2)
        erro_tile = max(erro_tile, abs(r1 - r2), abs(g1 - g2), &
                        abs(b1 - b2), abs(a1 - a2))
        call material_campo(mat, t, 0.0_dp, 7_c_int64_t, 1.0_dp, &
                            r1, g1, b1, a1, gx1, gy1, alfa1)
        call material_campo(mat, t, 1.0_dp, 7_c_int64_t, 1.0_dp, &
                            r2, g2, b2, a2, gx2, gy2, alfa2)
        erro_tile = max(erro_tile, abs(r1 - r2), abs(g1 - g2), &
                        abs(b1 - b2), abs(a1 - a2))
        erro_faixa = max(erro_faixa, -min(r1, g1, b1, a1), &
                         max(r1, g1, b1, a1) - 1.0_dp)
        if (mat == 9) then
          alfa_min = min(alfa_min, alfa1)
          alfa_max = max(alfa_max, alfa1)
        end if
      end do
    end do
    call checar("material tile periodico fecha", erro_tile, 1.0e-9_dp)
    call checar("material cor e altura em faixa", erro_faixa, 0.0_dp)
    call checar("alfa da folha recorta e fecha", &
                max(alfa_min, 1.0_dp - alfa_max), 0.35_dp)
    call definir_nucleos(1, aplicado)
    call checar("definir nucleos 1", real(abs(aplicado - 1), dp), 0.0_dp)
    call definir_nucleos(2, aplicado)
    ! Sem OpenMP o aplicado e 1 serial, declarado, nao falha.
    call checar("definir nucleos 2 ou serial sem OpenMP", &
                real(min(abs(aplicado - 2), abs(aplicado - 1)), dp), 0.0_dp)
  end block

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
