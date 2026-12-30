// Build da Ishtar: nucleo Fortran ligado ao mecanismo Rust.
//
// Portabilidade decidida aqui, sem esconder nada:
//   GFORTRAN=...              compilador Fortran, qualquer um
//   ISHTAR_OPENMP=auto|1|0    auto sonda -fopenmp, -qopenmp e
//                             -xopenmp compilando um programa
//                             minimo com omp_lib. Se nenhum
//                             funcionar, compila serial com
//                             aviso, porque as diretivas !$omp
//                             viram comentario e o resultado e o
//                             mesmo, so mais lento. Com 1, falha
//                             se nao houver OpenMP. Com 0, nem
//                             sonda: e o caminho do EeePC de um
//                             nucleo e do SPARC sem libgomp.
//   ISHTAR_SEM_FORTRAN=1      stub em C com a mesma C ABI, status
//                             99 em tudo que gera. Serve para
//                             diagnostico de perfil e portagem
//                             em maquina sem Fortran. Nao finge
//                             textura: geracao exige Fortran,
//                             por desenho da Haruna.
//   ISHTAR_FORTRAN_FLAGS=...  flags extras, separadas por espaco
//   ISHTAR_FORTRAN_LIBS=...   bibliotecas de runtime, separadas
//                             por virgula. Padrao pelo compilador:
//                             gfortran e flang pedem gfortran e
//                             gomp, ifx e ifort pedem ifcore e
//                             iomp5, Oracle pede f77compat e
//                             ftn. Sem OpenMP, a lib de OpenMP sai.
//   CC=...                    compilador C do stub sem Fortran
//
// A sonda so compila, nunca roda, entao cross para i686 e sparc64
// funciona se o compilador Fortran do alvo estiver no GFORTRAN e
// o ar do alvo estiver em AR.

use std::env;
use std::path::{Path, PathBuf};
use std::process::Command;

fn rodar(comando: &mut Command, descricao: &str) {
    let status = comando
        .status()
        .unwrap_or_else(|e| panic!("nao consegui executar {descricao}: {e}"));
    assert!(status.success(), "{descricao} falhou");
}

fn arquivar(ar: &str, biblioteca: &Path, objeto: &Path) {
    let _ = std::fs::remove_file(biblioteca);
    rodar(Command::new(ar).arg("crus").arg(biblioteca).arg(objeto), ar);
}

fn nome_base(caminho: &str) -> String {
    Path::new(caminho)
        .file_name()
        .map(|n| n.to_string_lossy().to_lowercase())
        .unwrap_or_else(|| caminho.to_lowercase())
}

fn sondar_openmp(compilador: &str, saida: &Path) -> Option<&'static str> {
    let fonte = saida.join("sonda_omp.f90");
    let objeto = saida.join("sonda_omp.o");
    std::fs::write(
        &fonte,
        "program sonda\n  use omp_lib\n  print *, omp_get_max_threads()\nend program sonda\n",
    )
    .ok()?;
    for flag in ["-fopenmp", "-qopenmp", "-xopenmp"] {
        let ok = Command::new(compilador)
            .args([flag, "-c"])
            .arg(&fonte)
            .arg("-o")
            .arg(&objeto)
            .current_dir(saida)
            .output()
            .map(|o| o.status.success())
            .unwrap_or(false);
        if ok {
            return Some(flag);
        }
    }
    None
}

fn stub_sem_fortran(saida: &Path, ar: &str) {
    let fonte = saida.join("ishtar_stub.c");
    let objeto = saida.join("ishtar_stub.o");
    let biblioteca = saida.join("libishtar_fortran.a");
    let codigo = r#"
int ishtar_versao(void) { return 0; }
int ishtar_gerar_nuvem(void) { return 99; }
int ishtar_gerar(void) { return 99; }
int ishtar_gerar_campos(void) { return 99; }
int ishtar_gerar_campos_sois(void) { return 99; }
int ishtar_definir_visibilidade_sois(void) { return 99; }
int ishtar_superficie_agua(void) { return 99; }
int ishtar_gerar_normal_agua(void) { return 99; }
int ishtar_sol_posicao(void) { return 99; }
int ishtar_sombra_solar(void) { return 99; }
int ishtar_fluxo_agua(void) { return 99; }
int ishtar_sombra_copas(void) { return 99; }
int ishtar_sol_posicao_dia(void) { return 99; }
int ishtar_detectar_quedas(void) { return 99; }
int ishtar_tempo_atm(void) { return 99; }
int ishtar_astronomia_definir(void) { return 99; }
int ishtar_astronomia_limpar(void) { return 0; }
int ishtar_astronomia_estado(void) { return 0; }
int ishtar_astronomia_cache(int *a, int *f) { if (a) *a = 0; if (f) *f = 0; return 0; }
int ishtar_gerar_material(void) { return 99; }
int ishtar_definir_nucleos(int n) { (void)n; return 1; }
int ishtar_nucleos_atual(void) { return 1; }
int ishtar_definir_limites(int w, int v, int e) { (void)w; (void)v; (void)e; return 0; }
"#;
    std::fs::write(&fonte, codigo).expect("escrevendo stub sem Fortran");
    let cc = env::var("CC").unwrap_or_else(|_| "cc".to_string());
    rodar(
        Command::new(&cc).args(["-O2", "-c"]).arg(&fonte).arg("-o").arg(&objeto),
        &cc,
    );
    arquivar(ar, &biblioteca, &objeto);
    println!("cargo:warning=ISHTAR_SEM_FORTRAN=1, stub sem geracao, so diagnostico");
}

fn main() {
    let raiz = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());
    let fonte = raiz.join("fortran/ishtar.f90");
    let saida = PathBuf::from(env::var("OUT_DIR").unwrap());
    let objeto = saida.join("ishtar.o");
    let biblioteca = saida.join("libishtar_fortran.a");

    println!("cargo:rerun-if-changed={}", fonte.display());
    println!("cargo:rerun-if-changed=build.rs");
    for var in [
        "GFORTRAN", "AR", "CC", "ISHTAR_OPENMP", "ISHTAR_SEM_FORTRAN",
        "ISHTAR_FORTRAN_FLAGS", "ISHTAR_FORTRAN_LIBS",
    ] {
        println!("cargo:rerun-if-env-changed={var}");
    }

    let ar = env::var("AR").unwrap_or_else(|_| "ar".to_string());
    println!("cargo:rustc-link-search=native={}", saida.display());
    println!("cargo:rustc-link-lib=static=ishtar_fortran");

    if env::var("ISHTAR_SEM_FORTRAN").as_deref() == Ok("1") {
        stub_sem_fortran(&saida, &ar);
        return;
    }

    let compilador = env::var("GFORTRAN").unwrap_or_else(|_| "gfortran".to_string());
    let base = nome_base(&compilador);
    let eh_gnu = base.contains("gfortran");
    let eh_flang = base.contains("flang");
    let eh_intel = base.contains("ifx") || base.contains("ifort");
    let eh_oracle = base.contains("sunf95") || base.ends_with("f95") || base.contains("f90");

    let modo_omp = env::var("ISHTAR_OPENMP").unwrap_or_else(|_| "auto".to_string());
    let flag_omp: Option<&str> = match modo_omp.as_str() {
        "0" | "nao" | "off" => None,
        "1" | "sim" | "on" => Some(sondar_openmp(&compilador, &saida).unwrap_or_else(|| {
            panic!(
                "ISHTAR_OPENMP=1 mas {compilador} nao compilou a sonda de \
                 OpenMP. Use ISHTAR_OPENMP=0 para o caminho serial."
            )
        })),
        _ => {
            let achada = sondar_openmp(&compilador, &saida);
            if achada.is_none() {
                println!(
                    "cargo:warning=OpenMP nao compilou com {compilador}, \
                     seguindo serial sem OpenMP, mesmo resultado"
                );
            }
            achada
        }
    };

    let mut cmd = Command::new(&compilador);
    // -cpp liga as guardas ISHTAR_SEM_OPENMP do nucleo.
    if eh_gnu || eh_flang {
        cmd.args(["-O3", "-std=f2008", "-Wall", "-cpp"]);
        if eh_gnu {
            cmd.arg("-fwrapv");
        }
    } else if eh_intel {
        cmd.args(["-O2", "-stand", "f08", "-fpp"]);
    } else if eh_oracle {
        cmd.args(["-O", "-fpp"]);
    } else {
        cmd.arg("-O2");
    }
    if let Some(flag) = flag_omp {
        cmd.arg(flag);
    } else {
        cmd.arg("-DISHTAR_SEM_OPENMP");
    }
    if let Ok(extras) = env::var("ISHTAR_FORTRAN_FLAGS") {
        for flag in extras.split_whitespace() {
            cmd.arg(flag);
        }
    }
    cmd.arg("-c").arg(&fonte).arg("-o").arg(&objeto).current_dir(&saida);
    let status = cmd.status().unwrap_or_else(|e| {
        panic!(
            "nao consegui executar {compilador}: {e}. Instale um compilador \
             Fortran, aponte GFORTRAN, ou use ISHTAR_SEM_FORTRAN=1 so para \
             diagnostico sem geracao."
        )
    });
    assert!(status.success(), "{compilador} falhou compilando {}", fonte.display());
    arquivar(&ar, &biblioteca, &objeto);

    let libs: Vec<String> = match env::var("ISHTAR_FORTRAN_LIBS") {
        Ok(texto) if !texto.trim().is_empty() => texto
            .split(',')
            .map(|s| s.trim().to_string())
            .filter(|s| !s.is_empty())
            .collect(),
        _ => {
            let mut v: Vec<&str> = if eh_intel {
                vec!["ifcore"]
            } else if eh_oracle {
                vec!["f77compat", "ftn"]
            } else {
                vec!["gfortran"]
            };
            if flag_omp.is_some() {
                if eh_intel {
                    v.push("iomp5");
                } else if eh_oracle {
                    v.push("mtmalloc");
                } else {
                    v.push("gomp");
                }
            }
            v.into_iter().map(|s| s.to_string()).collect()
        }
    };
    for lib in libs {
        println!("cargo:rustc-link-lib={lib}");
    }
    if flag_omp.is_none() {
        println!("cargo:warning=Ishtar compilada sem OpenMP, caminho serial");
    }
}
