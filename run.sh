#!/bin/sh
# Ishtar Open Shaders-Processor: comando unico para rodar.
#
#   ./run.sh                compila, gera amostras e abre a interface
#   ./run.sh smoke          compila e roda o smoke completo
#   ./run.sh smoke-rapido   smoke curto, para maquina pequena
#   ./run.sh hardware       relatorio do perfil de hardware
#
# Perfil adaptativo CPU somente, do EeePC 701 ao ThinkPad P:
#   ISHTAR_PERFIL=minimo ./run.sh
#   ISHTAR_TELA=800x480 ./run.sh smoke-rapido
#   ISHTAR_OPENMP=0 ./run.sh smoke-rapido
#   ISHTAR_SEM_FORTRAN=1 ./run.sh hardware
#   ISHTAR_SEM_DOWNLOAD=1 ./run.sh
#
# Maquina pequena, x86 de 32 bits e SPARC nunca baixam a toolchain
# portatil de cerca de 200 MB. Nelas o gfortran do sistema manda,
# com OpenMP se houver e serial se nao houver. O download so
# acontece em maquina comum sem gfortran nenhum, como antes.
set -eu

RAIZ=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cd "$RAIZ"

MODO="${1:-interface}"
case "$MODO" in
    smoke|smoke-rapido|hardware) shift ;;
    interface) ;;
    *) echo "uso: ./run.sh [interface|smoke|smoke-rapido|hardware]" >&2; exit 2 ;;
esac

erro() {
    echo "erro: $*" >&2
    exit 1
}

PERFIL="${ISHTAR_PERFIL:-auto}"
ARQ=$(uname -m 2>/dev/null || echo desconhecida)
SEM_DOWNLOAD="${ISHTAR_SEM_DOWNLOAD:-0}"
case "$PERFIL" in minimo|eeepc) SEM_DOWNLOAD=1 ;; esac
case "$ARQ" in i386|i486|i586|i686|sparc|sparc64|sun4*) SEM_DOWNLOAD=1 ;; esac
if [ "${ISHTAR_TELA:-}" = "800x480" ]; then
    SEM_DOWNLOAD=1
    [ "$PERFIL" = "auto" ] && PERFIL=minimo && ISHTAR_PERFIL=minimo && export ISHTAR_PERFIL
fi

# Compilar tambem respeita a maquina: poucos jobs no perfil
# minimo, para o cargo nao pedir memoria que o 701 nao tem.
if [ -z "${CARGO_BUILD_JOBS:-}" ]; then
    case "$PERFIL" in
        minimo|eeepc) CARGO_BUILD_JOBS=1; export CARGO_BUILD_JOBS ;;
        baixo) CARGO_BUILD_JOBS=2; export CARGO_BUILD_JOBS ;;
    esac
fi

# Rust: PATH ou instalacao padrao do rustup.
if ! command -v cargo >/dev/null 2>&1 && [ -x "$HOME/.cargo/bin/cargo" ]; then
    PATH="$HOME/.cargo/bin:$PATH"
    export PATH
fi
command -v cargo >/dev/null 2>&1 || erro "cargo nao encontrado. Instale o Rust com rustup: https://rustup.rs"

# Java 17 ou maior, so para a interface. Smoke e hardware nao precisam.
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
if [ "$MODO" = "interface" ] && ! java_ok; then
    erro "Java 17 ou maior nao encontrado (java e javac). A interface e opcional, a CLI e CPU somente: ./run.sh smoke-rapido"
fi

# gfortran com OpenMP de verdade: compila e roda um programa minimo.
gfortran_omp_ok() {
    [ -n "$1" ] && [ -x "$1" ] || return 1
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

if [ "${ISHTAR_SEM_FORTRAN:-0}" = "1" ]; then
    [ "$MODO" = "interface" ] && erro "ISHTAR_SEM_FORTRAN=1 e so diagnostico, sem geracao nem interface. Use ./run.sh hardware"
    echo "build sem Fortran: stub de diagnostico, geracao recusada"
elif [ -n "${GFORTRAN:-}" ] && [ -x "$GFORTRAN" ]; then
    GFORTRAN_BIN="$GFORTRAN"
elif command -v gfortran >/dev/null 2>&1; then
    # gfortran do sistema sempre ganha do download. Se o OpenMP
    # dele nao compilar, o build sonda e cai para serial sozinho.
    GFORTRAN_BIN=$(command -v gfortran)
elif [ -x "$TOOLCHAIN/env/bin/gfortran" ]; then
    echo "gfortran portatil reaproveitado de $TOOLCHAIN/env"
    GFORTRAN_BIN="$TOOLCHAIN/env/bin/gfortran"
elif [ "$SEM_DOWNLOAD" = "1" ]; then
    erro "gfortran nao encontrado e download desligado nesta maquina ($ARQ, perfil $PERFIL). Instale o gfortran do sistema ou rode ISHTAR_SEM_FORTRAN=1 ./run.sh hardware para diagnostico."
else
    case "$(uname -s)-$(uname -m)" in
        Linux-x86_64)  PLAT=linux-64 ;;
        Linux-aarch64) PLAT=linux-aarch64 ;;
        Darwin-x86_64) PLAT=osx-64 ;;
        Darwin-arm64)  PLAT=osx-arm64 ;;
        *) erro "sistema sem toolchain portatil automatica ($(uname -s) $(uname -m)). Instale gfortran e rode de novo." ;;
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
    gfortran_omp_ok "$TOOLCHAIN/env/bin/gfortran" || erro "gfortran portatil baixou mas nao passou no teste de OpenMP."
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

if [ -n "$GFORTRAN_BIN" ]; then
    echo "compilando a Ishtar em release com $GFORTRAN_BIN, perfil $PERFIL"
    GFORTRAN="$GFORTRAN_BIN" cargo build --release
else
    echo "compilando a Ishtar em release sem Fortran, perfil $PERFIL"
    cargo build --release
fi

case "$MODO" in
    smoke) exec ./target/release/ishtar smoke ;;
    smoke-rapido) exec ./target/release/ishtar smoke-rapido ;;
    hardware) exec ./target/release/ishtar hardware ;;
esac

# Amostras antes da interface: no perfil minimo elas esperam
# pedido explicito, para a janela abrir sem pagar quinze geracoes
# num nucleo de 900 MHz. ISHTAR_AMOSTRAS=1 forca, 0 pula sempre.
GERAR_AMOSTRAS="${ISHTAR_AMOSTRAS:-auto}"
if [ "$GERAR_AMOSTRAS" = "1" ] || { [ "$GERAR_AMOSTRAS" = "auto" ] && [ "$PERFIL" != "minimo" ] && [ "$PERFIL" != "eeepc" ]; }; then
    ./target/release/ishtar amostras amostras
else
    echo "amostras puladas no perfil $PERFIL, ISHTAR_AMOSTRAS=1 gera"
    mkdir -p amostras
fi
mkdir -p java/out
if [ ! -f java/out/IshtarPreview.class ] || [ java/IshtarPreview.java -nt java/out/IshtarPreview.class ]; then
    "$JAVAC_BIN" --release 17 -d java/out java/IshtarPreview.java
fi

# Heap da interface pelo perfil e desenho CPU somente, sem
# OpenGL nem XRender. ISHTAR_JAVA_XMX_MB manda por cima.
JAVA_OPCOES="-Dsun.java2d.opengl=false -Dsun.java2d.xrender=false"
if [ -n "${ISHTAR_JAVA_XMX_MB:-}" ]; then
    JAVA_OPCOES="$JAVA_OPCOES -Xms16m -Xmx${ISHTAR_JAVA_XMX_MB}m -XX:+UseSerialGC"
else
    case "$PERFIL" in
        minimo|eeepc) JAVA_OPCOES="$JAVA_OPCOES -Xms16m -Xmx96m -XX:+UseSerialGC" ;;
        baixo) JAVA_OPCOES="$JAVA_OPCOES -Xms16m -Xmx192m -XX:+UseSerialGC" ;;
    esac
fi
# shellcheck disable=SC2086
exec "$JAVA_BIN" $JAVA_OPCOES -cp java/out IshtarPreview "$RAIZ/target/release/ishtar" amostras
