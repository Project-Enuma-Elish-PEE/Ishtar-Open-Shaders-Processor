! Ishtar Open Shaders-Processor
! Nucleo Fortran: processamento de tipo, ceu, iluminacao e agua.
! Biblioteca chamavel via C ABI (bind(C)). Saida RGBA8, linha a linha,
! origem no canto superior esquerdo. Deterministico por semente.
module ishtar_nucleo
  use, intrinsic :: iso_c_binding, only: c_int, c_int64_t, c_float, c_ptr, c_f_pointer
  implicit none
  private
  public :: gerar

  integer(c_int), parameter, public :: TIPO_CEU = 1_c_int
  integer(c_int), parameter, public :: TIPO_AGUA = 2_c_int
  integer(c_int), parameter, public :: TIPO_ILUMINACAO = 3_c_int
  integer(c_int), parameter, public :: TIPO_CLASSIFICACAO = 4_c_int

contains

  ! Hash inteiro deterministico de (x, y, semente, canal) para [0,1).
  pure function hash2(x, y, semente, canal) result(v)
    integer(c_int64_t), intent(in) :: x, y, semente, canal
    real(c_float) :: v
    integer(c_int64_t) :: h
    h = semente + canal * 2685821657736338717_c_int64_t
    h = ieor(h, x * 3202034522624059733_c_int64_t)
    h = ieor(h, y * 3935559000370003845_c_int64_t)
    h = ieor(h, ishft(h, -29))
    h = h * 2685821657736338717_c_int64_t
    h = ieor(h, ishft(h, -32))
    v = real(iand(h, 16777215_c_int64_t), c_float) / 16777216.0_c_float
  end function hash2

  pure function suave(t) result(v)
    real(c_float), intent(in) :: t
    real(c_float) :: v
    v = t * t * (3.0_c_float - 2.0_c_float * t)
  end function suave

  ! Ruido de valor periodico: repete a cada "periodo" celulas, entao a
  ! textura fecha nas bordas (tileavel) quando periodo divide a grade.
  pure function ruido(u, v, periodo, semente, canal) result(r)
    real(c_float), intent(in) :: u, v
    integer(c_int64_t), intent(in) :: periodo, semente, canal
    real(c_float) :: r, fx, fy, a, b, c, d
    integer(c_int64_t) :: ix, iy, ix1, iy1
    ix = floor(u, c_int64_t); iy = floor(v, c_int64_t)
    fx = suave(u - real(ix, c_float)); fy = suave(v - real(iy, c_float))
    ix1 = ix + 1_c_int64_t; iy1 = iy + 1_c_int64_t
    a = hash2(modulo(ix, periodo), modulo(iy, periodo), semente, canal)
    b = hash2(modulo(ix1, periodo), modulo(iy, periodo), semente, canal)
    c = hash2(modulo(ix, periodo), modulo(iy1, periodo), semente, canal)
    d = hash2(modulo(ix1, periodo), modulo(iy1, periodo), semente, canal)
    r = a + (b - a) * fx + (c - a) * fy + (a - b - c + d) * fx * fy
  end function ruido

  pure function fbm(u, v, periodo, semente, canal, oitavas) result(r)
    real(c_float), intent(in) :: u, v
    integer(c_int64_t), intent(in) :: periodo, semente, canal
    integer, intent(in) :: oitavas
    real(c_float) :: r, amp, soma
    integer(c_int64_t) :: per
    integer :: i
    r = 0.0_c_float; amp = 0.5_c_float; soma = 0.0_c_float; per = periodo
    do i = 1, oitavas
      r = r + amp * ruido(u * real(per, c_float) / real(periodo, c_float), &
                          v * real(per, c_float) / real(periodo, c_float), &
                          per, semente, canal + int(i, c_int64_t))
      soma = soma + amp; amp = amp * 0.5_c_float; per = per * 2_c_int64_t
    end do
    r = r / soma
  end function fbm

  pure function limitar(v) result(r)
    real(c_float), intent(in) :: v
    real(c_float) :: r
    r = min(1.0_c_float, max(0.0_c_float, v))
  end function limitar

  pure subroutine misturar(r, g, b, r2, g2, b2, t)
    real(c_float), intent(inout) :: r, g, b
    real(c_float), intent(in) :: r2, g2, b2, t
    r = r + (r2 - r) * t; g = g + (g2 - g) * t; b = b + (b2 - b) * t
  end subroutine misturar

  ! Campo de altura do tipo: base comum da classificacao e da iluminacao.
  pure function altura(u, v, semente) result(h)
    real(c_float), intent(in) :: u, v
    integer(c_int64_t), intent(in) :: semente
    real(c_float) :: h
    h = fbm(u, v, 8_c_int64_t, semente, 11_c_int64_t, 5)
    h = h * h * (3.0_c_float - 2.0_c_float * h)
  end function altura

  ! Processamento de tipo: classifica cada pixel em agua, areia, grama,
  ! floresta, rocha ou neve por altura, umidade e inclinacao aproximada.
  pure subroutine cor_do_tipo(u, v, semente, r, g, b)
    real(c_float), intent(in) :: u, v
    integer(c_int64_t), intent(in) :: semente
    real(c_float), intent(out) :: r, g, b
    real(c_float) :: h, umid, detalhe, incl
    h = altura(u, v, semente)
    umid = fbm(u, v, 4_c_int64_t, semente, 23_c_int64_t, 4)
    detalhe = fbm(u, v, 32_c_int64_t, semente, 37_c_int64_t, 3)
    incl = abs(altura(u + 0.01_c_float, v, semente) - h) + &
           abs(altura(u, v + 0.01_c_float, semente) - h)
    if (h < 0.34_c_float) then
      r = 0.05_c_float; g = 0.25_c_float; b = 0.45_c_float
      call misturar(r, g, b, 0.15_c_float, 0.45_c_float, 0.60_c_float, h / 0.34_c_float)
    else if (h < 0.38_c_float) then
      r = 0.85_c_float; g = 0.76_c_float; b = 0.52_c_float
    else if (h < 0.62_c_float) then
      r = 0.25_c_float; g = 0.55_c_float; b = 0.22_c_float
      call misturar(r, g, b, 0.08_c_float, 0.32_c_float, 0.14_c_float, umid)
    else if (h < 0.80_c_float) then
      r = 0.45_c_float; g = 0.40_c_float; b = 0.36_c_float
    else
      r = 0.95_c_float; g = 0.96_c_float; b = 0.98_c_float
    end if
    if (incl > 0.05_c_float .and. h >= 0.38_c_float) then
      call misturar(r, g, b, 0.40_c_float, 0.36_c_float, 0.33_c_float, &
                    min(1.0_c_float, incl * 8.0_c_float))
    end if
    r = r * (0.88_c_float + 0.24_c_float * detalhe)
    g = g * (0.88_c_float + 0.24_c_float * detalhe)
    b = b * (0.88_c_float + 0.24_c_float * detalhe)
  end subroutine cor_do_tipo

  subroutine gerar(tipo, semente, largura, altura_px, tempo, sol_elev, sol_azim, saida, status)
    integer(c_int), intent(in) :: tipo, largura, altura_px
    integer(c_int64_t), intent(in) :: semente
    real(c_float), intent(in) :: tempo, sol_elev, sol_azim
    type(c_ptr), intent(in) :: saida
    integer(c_int), intent(out) :: status
    integer(1), pointer :: px(:)
    integer :: x, y, i
    real(c_float) :: u, v, r, g, b, n, nuvem, sol_x, sol_y, d, brilho
    real(c_float) :: h, hx, hy, nx, ny, nz, lx, ly, lz, difuso, espec
    real(c_float), parameter :: PI = 3.14159265_c_float

    status = 0_c_int
    if (largura <= 0 .or. altura_px <= 0) then
      status = 1_c_int; return
    end if
    if (tipo < 1_c_int .or. tipo > 4_c_int) then
      status = 2_c_int; return
    end if
    call c_f_pointer(saida, px, [int(largura, c_int64_t) * int(altura_px, c_int64_t) * 4_c_int64_t])

    lx = cos(sol_elev) * cos(sol_azim)
    ly = cos(sol_elev) * sin(sol_azim)
    lz = sin(sol_elev)
    sol_x = 0.5_c_float + 0.35_c_float * cos(sol_azim)
    sol_y = 0.75_c_float - 0.55_c_float * sin(sol_elev)

    do y = 0, altura_px - 1
      v = real(y, c_float) / real(altura_px, c_float)
      do x = 0, largura - 1
        u = real(x, c_float) / real(largura, c_float)
        select case (tipo)
        case (TIPO_CEU)
          ! Gradiente por elevacao do sol, disco solar, halo e nuvens fBm.
          r = 0.18_c_float + 0.55_c_float * v * v
          g = 0.42_c_float + 0.42_c_float * v * v
          b = 0.85_c_float + 0.10_c_float * v
          call misturar(r, g, b, 0.98_c_float, 0.55_c_float, 0.30_c_float, &
                        max(0.0_c_float, 0.45_c_float - sol_elev) * v * v)
          d = sqrt((u - sol_x)**2 + ((v - sol_y) * 1.6_c_float)**2)
          brilho = exp(-d * 9.0_c_float) * 0.55_c_float + exp(-d * 60.0_c_float)
          r = r + brilho; g = g + brilho * 0.85_c_float; b = b + brilho * 0.55_c_float
          nuvem = fbm(u * 6.0_c_float + tempo * 0.01_c_float, v * 3.0_c_float, &
                      6_c_int64_t, semente, 41_c_int64_t, 5)
          nuvem = max(0.0_c_float, (nuvem - 0.52_c_float) * 2.6_c_float)
          nuvem = nuvem * (0.35_c_float + 0.65_c_float * v)
          call misturar(r, g, b, 1.0_c_float, 0.98_c_float, 0.96_c_float, min(0.9_c_float, nuvem))
        case (TIPO_AGUA)
          ! Ondas somadas, normal por diferenca finita, especular do sol.
          n = fbm(u * 10.0_c_float + tempo * 0.05_c_float, &
                  v * 10.0_c_float - tempo * 0.03_c_float, &
                  10_c_int64_t, semente, 53_c_int64_t, 5)
          hx = fbm((u + 0.004_c_float) * 10.0_c_float + tempo * 0.05_c_float, &
                   v * 10.0_c_float - tempo * 0.03_c_float, &
                   10_c_int64_t, semente, 53_c_int64_t, 5) - n
          hy = fbm(u * 10.0_c_float + tempo * 0.05_c_float, &
                   (v + 0.004_c_float) * 10.0_c_float - tempo * 0.03_c_float, &
                   10_c_int64_t, semente, 53_c_int64_t, 5) - n
          nx = -hx * 14.0_c_float; ny = -hy * 14.0_c_float; nz = 1.0_c_float
          d = sqrt(nx*nx + ny*ny + nz*nz); nx = nx/d; ny = ny/d; nz = nz/d
          difuso = max(0.0_c_float, nx*lx + ny*ly + nz*lz)
          espec = difuso**24 * 0.9_c_float
          r = 0.04_c_float + 0.10_c_float * n + espec
          g = 0.28_c_float + 0.22_c_float * n + espec * 0.9_c_float
          b = 0.48_c_float + 0.30_c_float * n + espec * 0.7_c_float
          brilho = max(0.0_c_float, (n - 0.72_c_float) * 3.0_c_float)
          r = r + brilho * 0.5_c_float; g = g + brilho * 0.55_c_float; b = b + brilho * 0.5_c_float
        case (TIPO_CLASSIFICACAO)
          call cor_do_tipo(u, v, semente, r, g, b)
        case (TIPO_ILUMINACAO)
          ! Cor do tipo sombreada pela normal do campo de altura e pelo sol.
          call cor_do_tipo(u, v, semente, r, g, b)
          h = altura(u, v, semente)
          hx = altura(u + 0.006_c_float, v, semente) - h
          hy = altura(u, v + 0.006_c_float, semente) - h
          nx = -hx * 22.0_c_float; ny = -hy * 22.0_c_float; nz = 1.0_c_float
          d = sqrt(nx*nx + ny*ny + nz*nz); nx = nx/d; ny = ny/d; nz = nz/d
          difuso = max(0.0_c_float, nx*lx + ny*ly + nz*lz)
          brilho = 0.32_c_float + 0.85_c_float * difuso
          r = r * brilho * (0.92_c_float + 0.16_c_float * sin(sol_elev))
          g = g * brilho
          b = b * brilho * (1.06_c_float - 0.14_c_float * sin(sol_elev))
        end select
        i = (y * largura + x) * 4
        px(i + 1) = int(limitar(r) * 255.0_c_float, 1)
        px(i + 2) = int(limitar(g) * 255.0_c_float, 1)
        px(i + 3) = int(limitar(b) * 255.0_c_float, 1)
        px(i + 4) = int(-1, 1)
      end do
    end do
  end subroutine gerar

end module ishtar_nucleo

function ishtar_versao() bind(C, name="ishtar_versao") result(v)
  use, intrinsic :: iso_c_binding, only: c_int
  integer(c_int) :: v
  v = 1_c_int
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
