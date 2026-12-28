! Suite de validacao matematica da Ishtar, iteracao 2.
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
