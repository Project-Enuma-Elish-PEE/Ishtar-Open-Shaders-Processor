use ishtar::{escrever_png, fnv1a64, gerar, versao_nucleo, Mecanismo, Pedido, Tipo};
use std::path::PathBuf;
use std::time::Instant;

fn amostras() -> Vec<Pedido> {
    let mut ceu = Pedido::novo(Tipo::Ceu, 7, 512, 256);
    ceu.sol_elev = 0.65;
    let mut por_do_sol = Pedido::novo(Tipo::Ceu, 7, 512, 256);
    por_do_sol.sol_elev = 0.08;
    por_do_sol.sol_azim = 2.4;
    let mut agua = Pedido::novo(Tipo::Agua, 7, 512, 512);
    agua.tempo = 3.0;
    let tipo = Pedido::novo(Tipo::Classificacao, 7, 512, 512);
    let mut iluminacao = Pedido::novo(Tipo::Iluminacao, 7, 512, 512);
    iluminacao.sol_elev = 0.55;
    iluminacao.sol_azim = 0.8;
    vec![ceu, por_do_sol, agua, tipo, iluminacao]
}

fn nome_amostra(p: &Pedido, indice: usize) -> String {
    match (p.tipo, indice) {
        (Tipo::Ceu, 1) => "ceu-por-do-sol.png".to_string(),
        _ => format!("{}.png", p.tipo.nome()),
    }
}

fn comando_amostras(dir: &str) -> i32 {
    let dir = PathBuf::from(dir);
    if let Err(e) = std::fs::create_dir_all(&dir) {
        eprintln!("nao consegui criar {}: {e}", dir.display());
        return 1;
    }
    let mut mecanismo = Mecanismo::novo();
    for pedido in amostras() {
        mecanismo.enfileirar(pedido);
    }
    let mut indice = 0;
    while let Some(resultado) = mecanismo.processar_proximo() {
        match resultado {
            Ok((textura, do_cache)) => {
                let nome = nome_amostra(&textura.pedido, indice);
                let caminho = dir.join(&nome);
                if let Err(e) = escrever_png(&textura, &caminho) {
                    eprintln!("falha escrevendo {}: {e}", caminho.display());
                    return 1;
                }
                let pacote = textura.serializar();
                println!(
                    "{} {}x{} semente {} geracao {:.2} ms pacote {} bytes hash {:016x} cache {}",
                    caminho.display(),
                    textura.pedido.largura,
                    textura.pedido.altura,
                    textura.pedido.semente,
                    textura.tempo_geracao.as_secs_f64() * 1000.0,
                    pacote.len(),
                    fnv1a64(&textura.rgba),
                    if do_cache { "hit" } else { "miss" },
                );
            }
            Err(e) => {
                eprintln!("falha gerando amostra: {e}");
                return 1;
            }
        }
        indice += 1;
    }
    println!(
        "cache: {} itens, {} acertos, {} faltas",
        mecanismo.itens_cache(),
        mecanismo.acertos,
        mecanismo.faltas
    );
    0
}

fn comando_smoke() -> i32 {
    let mut falhas = 0;
    let mut checar = |nome: &str, ok: bool| {
        println!("{} {}", if ok { "ok  " } else { "FALHA" }, nome);
        if !ok {
            falhas += 1;
        }
    };

    checar("versao do nucleo Fortran e 1", versao_nucleo() == 1);

    for tipo in [Tipo::Ceu, Tipo::Agua, Tipo::Iluminacao, Tipo::Classificacao] {
        let pedido = Pedido::novo(tipo, 42, 128, 128);
        match gerar(pedido) {
            Ok(t) => {
                checar(
                    &format!("{} gera buffer completo", tipo.nome()),
                    t.rgba.len() == 128 * 128 * 4,
                );
                let cores: std::collections::HashSet<&[u8]> =
                    t.rgba.chunks_exact(4).collect();
                checar(
                    &format!("{} nao e cor chapada ({} cores)", tipo.nome(), cores.len()),
                    cores.len() > 50,
                );
                checar(
                    &format!("{} alfa opaco", tipo.nome()),
                    t.rgba.chunks_exact(4).all(|p| p[3] == 255),
                );
            }
            Err(e) => checar(&format!("{} gera: {e}", tipo.nome()), false),
        }
    }

    // Determinismo por semente e sensibilidade a semente.
    let a = gerar(Pedido::novo(Tipo::Agua, 99, 128, 128)).unwrap();
    let b = gerar(Pedido::novo(Tipo::Agua, 99, 128, 128)).unwrap();
    let c = gerar(Pedido::novo(Tipo::Agua, 100, 128, 128)).unwrap();
    checar("mesma semente, mesmo buffer", a.rgba == b.rgba);
    checar("semente diferente, buffer diferente", a.rgba != c.rgba);

    // Cache hit e miss pela fila.
    let mut mecanismo = Mecanismo::novo();
    mecanismo.enfileirar(Pedido::novo(Tipo::Ceu, 5, 64, 64));
    mecanismo.enfileirar(Pedido::novo(Tipo::Ceu, 5, 64, 64));
    mecanismo.enfileirar(Pedido::novo(Tipo::Ceu, 6, 64, 64));
    let r1 = mecanismo.processar_proximo().unwrap().unwrap();
    let r2 = mecanismo.processar_proximo().unwrap().unwrap();
    let r3 = mecanismo.processar_proximo().unwrap().unwrap();
    checar("primeiro pedido e miss", !r1.1);
    checar("pedido repetido e hit", r2.1);
    checar("semente nova e miss", !r3.1);
    checar("hit devolve o mesmo buffer", r1.0.rgba == r2.0.rgba);
    checar(
        "contadores do cache",
        mecanismo.acertos == 1 && mecanismo.faltas == 2 && mecanismo.itens_cache() == 2,
    );

    // Serializacao: cabecalho de 48 bytes mais payload, hash confere.
    let pacote = a.serializar();
    checar(
        "pacote tem cabecalho mais payload",
        pacote.len() == 48 + a.rgba.len() && &pacote[0..4] == b"ISHT",
    );
    let hash_pacote = u64::from_le_bytes(pacote[40..48].try_into().unwrap());
    checar("hash do pacote confere", hash_pacote == fnv1a64(&a.rgba));
    checar(
        "payload do pacote e o buffer",
        &pacote[48..] == a.rgba.as_slice(),
    );

    // Erros limpos.
    checar(
        "dimensao zero e erro, nao crash",
        gerar(Pedido::novo(Tipo::Ceu, 1, 0, 64)).is_err(),
    );

    if falhas == 0 {
        println!("smoke: tudo passou");
        0
    } else {
        println!("smoke: {falhas} falhas");
        1
    }
}

fn comando_bench() -> i32 {
    for tipo in [Tipo::Ceu, Tipo::Agua, Tipo::Iluminacao, Tipo::Classificacao] {
        for lado in [256u32, 512, 1024] {
            let mut tempos = Vec::new();
            let mut pacote_len = 0;
            for repeticao in 0..5 {
                let pedido = Pedido::novo(tipo, 1000 + repeticao, lado, lado);
                let inicio = Instant::now();
                let textura = gerar(pedido).unwrap();
                tempos.push(inicio.elapsed().as_secs_f64() * 1000.0);
                pacote_len = textura.serializar().len();
            }
            tempos.sort_by(|a, b| a.partial_cmp(b).unwrap());
            println!(
                "{} {}x{} mediana {:.2} ms min {:.2} ms max {:.2} ms pacote {} bytes",
                tipo.nome(),
                lado,
                lado,
                tempos[2],
                tempos[0],
                tempos[4],
                pacote_len
            );
        }
    }
    0
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let codigo = match args.get(1).map(|s| s.as_str()) {
        Some("amostras") => comando_amostras(args.get(2).map(|s| s.as_str()).unwrap_or("amostras")),
        Some("smoke") => comando_smoke(),
        Some("bench") => comando_bench(),
        _ => {
            eprintln!("uso: ishtar amostras [dir] | smoke | bench");
            2
        }
    };
    std::process::exit(codigo);
}
