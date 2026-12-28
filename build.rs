use std::env;
use std::path::PathBuf;
use std::process::Command;

fn main() {
    let raiz = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());
    let fonte = raiz.join("fortran/ishtar.f90");
    let saida = PathBuf::from(env::var("OUT_DIR").unwrap());
    let objeto = saida.join("ishtar.o");
    let biblioteca = saida.join("libishtar_fortran.a");

    println!("cargo:rerun-if-changed={}", fonte.display());
    println!("cargo:rerun-if-env-changed=GFORTRAN");

    let gfortran = env::var("GFORTRAN").unwrap_or_else(|_| "gfortran".to_string());
    let status = Command::new(&gfortran)
        .args(["-O3", "-std=f2008", "-Wall", "-fwrapv", "-fopenmp", "-c"])
        .arg(&fonte)
        .arg("-o")
        .arg(&objeto)
        .current_dir(&saida)
        .status()
        .unwrap_or_else(|e| panic!("nao consegui executar {gfortran}: {e}. Instale gfortran ou aponte GFORTRAN para o binario."));
    assert!(status.success(), "gfortran falhou compilando {}", fonte.display());

    let ar = env::var("AR").unwrap_or_else(|_| "ar".to_string());
    let _ = std::fs::remove_file(&biblioteca);
    let status = Command::new(&ar)
        .arg("crus")
        .arg(&biblioteca)
        .arg(&objeto)
        .status()
        .unwrap_or_else(|e| panic!("nao consegui executar {ar}: {e}"));
    assert!(status.success(), "ar falhou criando {}", biblioteca.display());

    println!("cargo:rustc-link-search=native={}", saida.display());
    println!("cargo:rustc-link-lib=static=ishtar_fortran");
    println!("cargo:rustc-link-lib=gfortran");
    println!("cargo:rustc-link-lib=gomp");
}
