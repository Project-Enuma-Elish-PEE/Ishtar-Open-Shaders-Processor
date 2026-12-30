#!/bin/sh
# Suite de validacao matematica da Ishtar mais smoke do mecanismo.
# Uso: ./validar.sh            suite completa mais smoke
#      ./validar.sh rapido     suite completa mais smoke-rapido
#      ISHTAR_OPENMP=0 ./validar.sh rapido
# Sem OpenMP a suite roda serial, mesmo resultado. Sem Fortran
# nao ha suite matematica: use ISHTAR_SEM_FORTRAN=1 ./run.sh hardware
set -eu
GFORTRAN="${GFORTRAN:-gfortran}"
SAIDA="$(mktemp -d)"
trap 'rm -rf "$SAIDA"' EXIT
if [ "${ISHTAR_OPENMP:-auto}" = "0" ]; then
  "$GFORTRAN" -O3 -std=f2008 -Wall -fwrapv -cpp -DISHTAR_SEM_OPENMP \
    fortran/ishtar.f90 fortran/validacao.f90 -o "$SAIDA/validacao"
else
  "$GFORTRAN" -O3 -std=f2008 -Wall -fwrapv -cpp -fopenmp \
    fortran/ishtar.f90 fortran/validacao.f90 -o "$SAIDA/validacao"
fi
OMP_NUM_THREADS="${OMP_NUM_THREADS:-1}" "$SAIDA/validacao"
GFORTRAN="$GFORTRAN" cargo build --release
if [ "${1:-}" = "rapido" ]; then
  ./target/release/ishtar smoke-rapido
else
  ./target/release/ishtar smoke
fi
