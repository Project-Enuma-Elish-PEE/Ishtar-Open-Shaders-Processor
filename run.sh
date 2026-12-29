#!/bin/sh
# Ishtar Open Shaders-Processor: comando unico para rodar.
#
#   ./run.sh          compila, gera as amostras e abre a interface de gerador
#   ./run.sh smoke    compila e roda o smoke headless, sem janela
#
# Detecta Rust, Java 17 ou maior e gfortran com OpenMP. Se faltar
# gfortran, baixa uma toolchain portatil para a pasta do usuario, sem
# sudo e sem tocar no sistema, e reusa nas proximas vezes. A mesma
# toolchain serve para o EET. Para mudar o lugar, aponte
# ENUMA_TOOLCHAIN para outra pasta.
set -eu

RAIZ=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cd "$RAIZ"

MODO="${1:-interface}"
if [ "$MODO" = "smoke" ]; then
    shift
fi

erro() {
    echo "erro: $*" >&2
    exit 1
}

# Rust: PATH ou instalacao padrao do rustup.
if ! command -v cargo >/dev/null 2>&1 && [ -x "$HOME/.cargo/bin/cargo" ]; then
    PATH="$HOME/.cargo/bin:$PATH"
    export PATH
fi
command -v cargo >/dev/null 2>&1 || erro "cargo nao encontrado. Instale o Rust com rustup: https://rustup.rs"

# Java 17 ou maior, so para a interface. O smoke nao precisa.
java_ok() {
    JAVA_BIN=""
    JAVAC_BIN=""
    if [ -n "${JAVA_HOME:-}" ] && [ -x "$JAVA_HOME/bin/java" ] && [ -x "$JAVA_HOME/bin/javac" ]; then
        JAVA_BIN="$JAVA_HOME/bin/java"
        JAVAC_BIN="$JAVA_HOME/bin/javac"
    elif command -v java >/dev/null 2>&1 && command -v javac >/dev/null 2>&1; then
        JAVA_BIN=java
        JAVAC_BIN=javac
    else
        return 1
    fi
    versao=$("$JAVA_BIN" -version 2>&1 | head -n 1 | sed -E 's/.*version "([0-9]+).*/\1/')
    case "$versao" in
        ''|*[!0-9]*) return 1 ;;
    esac
    [ "$versao" -ge 17 ]
}
if [ "$MODO" != "smoke" ] && ! java_ok; then
    erro "Java 17 ou maior nao encontrado (java e javac). Instale um JDK 17+ ou aponte JAVA_HOME. Para testar sem janela: ./run.sh smoke"
fi

# gfortran com OpenMP de verdade: compila e roda um programa minimo.
gfortran_ok() {
    [ -n "$1" ] && [ -x "$1" ] || return 1
    # carimbo: mesmo binario ja testado nao recompila o teste
    carimbo="${XDG_CACHE_HOME:-$HOME/.cache}/enuma-elish/gfortran-ok"
    if [ -f "$carimbo" ] && [ "$(cat "$carimbo" 2>/dev/null)" = "$1" ]; then
        return 0
    fi
    tmp=$(mktemp -d)
    printf 'program t\n  use omp_lib\n  print *, omp_get_max_threads()\nend program t\n' > "$tmp/t.f90"
    if "$1" -fopenmp "$tmp/t.f90" -o "$tmp/t" >/dev/null 2>&1 && "$tmp/t" >/dev/null 2>&1; then
        rm -rf "$tmp"
        mkdir -p "$(dirname "$carimbo")" && printf '%s' "$1" > "$carimbo"
        return 0
    fi
    rm -rf "$tmp"
    return 1
}

TOOLCHAIN="${ENUMA_TOOLCHAIN:-${XDG_CACHE_HOME:-$HOME/.cache}/enuma-elish/toolchain}"
GFORTRAN_BIN=""

if [ -n "${GFORTRAN:-}" ] && gfortran_ok "$GFORTRAN"; then
    GFORTRAN_BIN="$GFORTRAN"
elif command -v gfortran >/dev/null 2>&1 && gfortran_ok "$(command -v gfortran)"; then
    GFORTRAN_BIN=$(command -v gfortran)
elif gfortran_ok "$TOOLCHAIN/env/bin/gfortran"; then
    echo "gfortran portatil reaproveitado de $TOOLCHAIN/env"
    GFORTRAN_BIN="$TOOLCHAIN/env/bin/gfortran"
else
    case "$(uname -s)-$(uname -m)" in
        Linux-x86_64)  PLAT=linux-64 ;;
        Linux-aarch64) PLAT=linux-aarch64 ;;
        Darwin-x86_64) PLAT=osx-64 ;;
        Darwin-arm64)  PLAT=osx-arm64 ;;
        *) erro "sistema sem toolchain portatil automatica ($(uname -s) $(uname -m)). Instale gfortran com OpenMP e rode de novo, ou use WSL no Windows." ;;
    esac
    echo "gfortran nao encontrado. Baixando toolchain portatil, sem sudo:"
    echo "  micromamba de https://micro.mamba.pm/api/micromamba/$PLAT/latest"
    echo "  gfortran do conda-forge, para $TOOLCHAIN"
    echo "  e um download grande, cerca de 200 MB no linux-64, uma vez so."
    mkdir -p "$TOOLCHAIN"
    if command -v curl >/dev/null 2>&1; then
        curl -Ls "https://micro.mamba.pm/api/micromamba/$PLAT/latest" | tar -xj -C "$TOOLCHAIN" bin/micromamba
    elif command -v wget >/dev/null 2>&1; then
        wget -qO- "https://micro.mamba.pm/api/micromamba/$PLAT/latest" | tar -xj -C "$TOOLCHAIN" bin/micromamba
    else
        erro "preciso de curl ou wget para baixar a toolchain portatil."
    fi
    MAMBA_ROOT_PREFIX="$TOOLCHAIN/mamba-root" "$TOOLCHAIN/bin/micromamba" create -y \
        -p "$TOOLCHAIN/env" -c conda-forge gfortran
    gfortran_ok "$TOOLCHAIN/env/bin/gfortran" || erro "gfortran portatil baixou mas nao passou no teste de OpenMP."
    GFORTRAN_BIN="$TOOLCHAIN/env/bin/gfortran"
fi

# Se o gfortran e o portatil, o linker e o runtime precisam achar as
# bibliotecas dele, libgfortran e libgomp.
case "$GFORTRAN_BIN" in
    "$TOOLCHAIN"/*)
        LIBS="$TOOLCHAIN/env/lib"
        LIBRARY_PATH="$LIBS${LIBRARY_PATH:+:$LIBRARY_PATH}"
        export LIBRARY_PATH
        case "$(uname -s)" in
            Darwin)
                DYLD_LIBRARY_PATH="$LIBS${DYLD_LIBRARY_PATH:+:$DYLD_LIBRARY_PATH}"
                export DYLD_LIBRARY_PATH
                ;;
            *)
                LD_LIBRARY_PATH="$LIBS${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
                export LD_LIBRARY_PATH
                ;;
        esac
        if ! command -v ar >/dev/null 2>&1; then
            for candidato in "$TOOLCHAIN"/env/bin/*-ar; do
                if [ -x "$candidato" ]; then
                    AR="$candidato"
                    export AR
                    break
                fi
            done
        fi
        ;;
esac

echo "compilando a Ishtar em release com $GFORTRAN_BIN"
# janela abre sem pagar build a cada vez: so compila se o binario
# faltar ou alguma fonte for mais nova que ele
if [ ! -x target/release/ishtar ] || [ -n "$(find src fortran build.rs Cargo.toml Cargo.lock -newer target/release/ishtar -print -quit 2>/dev/null)" ]; then
    GFORTRAN="$GFORTRAN_BIN" cargo build --release
else
    echo "binario atual, pulando cargo build"
fi

if [ "$MODO" = "smoke" ]; then
    exec ./target/release/ishtar smoke
fi

./target/release/ishtar amostras amostras
mkdir -p java/out
if [ ! -f java/out/IshtarPreview.class ] || [ java/IshtarPreview.java -nt java/out/IshtarPreview.class ]; then
    "$JAVAC_BIN" -d java/out java/IshtarPreview.java
fi
exec "$JAVA_BIN" -cp java/out IshtarPreview "$RAIZ/target/release/ishtar" amostras
