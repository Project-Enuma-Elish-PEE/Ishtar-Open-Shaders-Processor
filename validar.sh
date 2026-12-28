#!/bin/sh
# Suite de validacao matematica da Ishtar mais smoke do mecanismo.
# Uso: ./validar.sh
set -eu
GFORTRAN="${GFORTRAN:-gfortran}"
SAIDA="$(mktemp -d)"
trap 'rm -rf "$SAIDA"' EXIT
"$GFORTRAN" -O3 -std=f2008 -Wall -fwrapv -fopenmp \
  fortran/ishtar.f90 fortran/validacao.f90 -o "$SAIDA/validacao"
OMP_NUM_THREADS="${OMP_NUM_THREADS:-1}" "$SAIDA/validacao"
cargo build --release
./target/release/ishtar smoke
