use ishtar::{
    analisar_tela, bytes_rgba, cache_panorama_astros, comprimir, cor_copa,
    descomprimir, desenhar_arvores, definir_astronomia, definir_limites,
    escrever_png, fnv1a64, gerar, gerar_campos, gerar_com_limites,
    gerar_material_com_limites, limites_atuais, mapa_normal_agua,
    superficie_agua, versao_nucleo, Astronomia, CamposEnki, GeneroNuvem,
    definir_nucleos, definir_tempo_atm, gerar_material, nucleos_atual,
    LimitesHardware, MarcaArvore, Material, Mecanismo, Pedido,
    PerfilHardware, TempoAtmosferico, Tipo, Textura,
    detalhe_mundo, chave_tile, AguaDuasEscalas,
};
use std::path::PathBuf;
use std::time::Instant;

fn amostras() -> Vec<Pedido> {
    // Lado pelo perfil: no minimo as amostras sao 256, para o
    // comando unico nao pedir textura de ThinkPad no EeePC.
    let lado = limites_atuais().amostra_lado;
    let mut ceu = Pedido::novo(Tipo::Ceu, 7, lado, lado / 2);
    ceu.sol_elev = 0.65;
    let mut por_do_sol = Pedido::novo(Tipo::Ceu, 7, lado, lado / 2);
    por_do_sol.sol_elev = 0.08;
    por_do_sol.sol_azim = 2.4;
    let mut agua = Pedido::novo(Tipo::Agua, 7, lado, lado);
    agua.tempo = 3.0;
    let tipo = Pedido::novo(Tipo::Classificacao, 7, lado, lado);
    let mut iluminacao = Pedido::novo(Tipo::Iluminacao, 7, lado, lado);
    iluminacao.sol_elev = 0.55;
    iluminacao.sol_azim = 0.8;
    let mut lista = vec![ceu, por_do_sol, agua, tipo, iluminacao];
    for genero in GeneroNuvem::generos() {
        let mut pedido = Pedido::novo(Tipo::Ceu, 7, lado, lado / 2);
        pedido.sol_elev = 0.35;
        pedido.sol_azim = 0.7;
        pedido.genero_nuvem = genero;
        lista.push(pedido);
    }
    lista
}

fn nome_amostra(p: &Pedido, indice: usize) -> String {
    match (p.tipo, indice) {
        (Tipo::Ceu, 1) => "ceu-por-do-sol.png".to_string(),
        (Tipo::Ceu, i) if i >= 5 => format!("ceu-{}.png", p.genero_nuvem.nome()),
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

/// Amostras de astronomia em 1024x512: noite limpa, por do sol
/// com lua em cirrus, dois sois em cirrus e galaxia. Imprime
/// tempo de cada uma, o cache do mecanismo numa repeticao e o
/// cache do panorama inercial girando a fase de rotacao, que nao
/// refaz a integracao do fundo.
fn comando_amostras_astronomia(dir: &str) -> i32 {
    let dir = PathBuf::from(dir);
    if let Err(e) = std::fs::create_dir_all(&dir) {
        eprintln!("nao consegui criar {}: {e}", dir.display());
        return 1;
    }
    let cenarios: [(&str, &str, GeneroNuvem); 4] = [
        ("noite-limpa", "noite-limpa.png", GeneroNuvem::SemNuvem),
        ("por-do-sol-lua", "por-do-sol-lua.png", GeneroNuvem::Cirrus),
        ("dois-sois", "dois-sois.png", GeneroNuvem::Cirrus),
        ("galaxia", "galaxia.png", GeneroNuvem::SemNuvem),
    ];
    let mut mecanismo = Mecanismo::novo();
    let mut pedido_galaxia = None;
    for (preset, arquivo, genero) in cenarios {
        let lado = (limites_atuais().amostra_lado * 2).min(1024);
        let mut pedido = Pedido::novo(Tipo::Ceu, 7, lado, lado / 2);
        pedido.genero_nuvem = genero;
        pedido.astronomia = Astronomia::preset(preset);
        if preset == "galaxia" {
            pedido_galaxia = Some(pedido);
        }
        let inicio = Instant::now();
        match mecanismo.atender(pedido) {
            Ok((textura, do_cache)) => {
                let caminho = dir.join(arquivo);
                if let Err(e) = escrever_png(&textura, &caminho) {
                    eprintln!("falha escrevendo {}: {e}", caminho.display());
                    return 1;
                }
                let (acertos, faltas) = cache_panorama_astros();
                println!(
                    "{} preset {} genero {} geracao {:.2} ms parede {:.2} ms hash {:016x} cache {} panorama acertos {} faltas {}",
                    caminho.display(), preset, genero.nome(),
                    textura.tempo_geracao.as_secs_f64() * 1000.0,
                    inicio.elapsed().as_secs_f64() * 1000.0,
                    fnv1a64(&textura.rgba),
                    if do_cache { "hit" } else { "miss" },
                    acertos, faltas,
                );
            }
            Err(e) => {
                eprintln!("falha gerando {preset}: {e}");
                return 1;
            }
        }
    }
    if let Some(pedido) = pedido_galaxia {
        let inicio = Instant::now();
        let (_, do_cache) = mecanismo.atender(pedido).unwrap();
        println!(
            "repeticao galaxia cache {} em {:.3} ms, mecanismo {} acertos {} faltas",
            if do_cache { "hit" } else { "miss" },
            inicio.elapsed().as_secs_f64() * 1000.0,
            mecanismo.acertos, mecanismo.faltas,
        );
        let mut girado = pedido;
        if let Some(astro) = &mut girado.astronomia {
            astro.fase_rotacao_rad += 0.3;
        }
        let inicio = Instant::now();
        let (textura, _) = mecanismo.atender(girado).unwrap();
        let (acertos, faltas) = cache_panorama_astros();
        println!(
            "galaxia fase girada geracao {:.2} ms parede {:.2} ms hash {:016x} panorama acertos {} faltas {}",
            textura.tempo_geracao.as_secs_f64() * 1000.0,
            inicio.elapsed().as_secs_f64() * 1000.0,
            fnv1a64(&textura.rgba), acertos, faltas,
        );
    }
    0
}

/// Estado da efemeride de um preset, para conferir posicao,
/// intensidade, fase e eclipse sem renderizar.
fn comando_astronomia(args: &[String]) -> i32 {
    let mut astro = match Astronomia::preset("noite-limpa") {
        Some(a) => a,
        None => return 1,
    };
    let mut nome = "noite-limpa".to_string();
    let mut i = 0;
    while i < args.len() {
        let v = args.get(i + 1).cloned().unwrap_or_default();
        match args[i].as_str() {
            "--preset" => match Astronomia::preset(&v) {
                Some(a) => { astro = a; nome = v.clone(); }
                None => {
                    eprintln!("preset de astronomia desconhecido {v} ({})",
                              Astronomia::presets().join("|"));
                    return 2;
                }
            },
            "--t" => astro.t_dias = v.parse().unwrap_or(f64::NAN),
            "--fase" => astro.fase_rotacao_rad = v.parse().unwrap_or(f64::NAN),
            "--lat" => astro.latitude_rad = v.parse().unwrap_or(f64::NAN),
            "--sois" => astro = astro.com_quantidades(v.parse().unwrap_or(1), astro.n_luas),
            "--luas" => astro = astro.com_quantidades(astro.n_sois, v.parse().unwrap_or(0)),
            "--ganho-galaxia" => astro.ganho_galaxia = v.parse().unwrap_or(f64::NAN),
            "--ganho-nebulosa" => astro.ganho_nebulosa = v.parse().unwrap_or(f64::NAN),
            "--ganho-estrelas" => astro.ganho_estrelas = v.parse().unwrap_or(f64::NAN),
            "--ganho-luar" => astro.ganho_luar = v.parse().unwrap_or(f64::NAN),
            "--exposicao" => astro.exposicao = v.parse().unwrap_or(f64::NAN),
            "--cor-forte" => astro.cor_forte = v.parse().unwrap_or(f64::NAN),
            outro => {
                eprintln!("opcao desconhecida {outro}");
                return 2;
            }
        }
        i += 2;
    }
    astro.validar_editor();
    match definir_astronomia(&astro) {
        Ok(estado) => {
            println!("preset {} t {:.3} dias fase {:.3} lat {:.3} rotacao {:.3} exposicao_fundo {:.4}",
                     nome, astro.t_dias, astro.fase_rotacao_rad,
                     astro.latitude_rad, estado.rotacao_rad,
                     estado.exposicao_fundo);
            for (i, sol) in estado.sois.iter().enumerate() {
                println!("sol {} elev {:.4} azim {:.4} dist {:.4} UA intensidade {:.3} raio_ang {:.5} cor {:.3} {:.3} {:.3} eclipse {:.4}",
                         i, sol.elevacao_rad, sol.azimute_rad,
                         sol.distancia_ua, sol.intensidade,
                         sol.raio_angular_rad, sol.cor[0], sol.cor[1],
                         sol.cor[2], sol.eclipse);
            }
            for (i, lua) in estado.luas.iter().enumerate() {
                println!("lua {} elev {:.4} azim {:.4} dist {:.0} km raio_ang {:.5} fase {:.4} albedo {:.2} sombra_planeta {:.4}",
                         i, lua.elevacao_rad, lua.azimute_rad,
                         lua.distancia_km, lua.raio_angular_rad,
                         lua.fase, lua.albedo, lua.sombra_planeta);
            }
            0
        }
        Err(e) => {
            eprintln!("{e}");
            1
        }
    }
}

/// Relatorio do perfil de hardware vigente e da tabela inteira.
/// E o diagnostico que roda em qualquer maquina, inclusive no
/// build sem Fortran, antes de culpar a geracao.
fn comando_hardware() -> i32 {
    let limites = limites_atuais();
    println!("{}", limites.resumo());
    println!(
        "nucleo Fortran versao {} threads aplicadas {}",
        versao_nucleo(),
        nucleos_atual()
    );
    if versao_nucleo() == 0 {
        println!("build sem Fortran: perfil e diagnostico ok, geracao recusada com status 99");
    }
    for perfil in PerfilHardware::todos() {
        let l = LimitesHardware::do_perfil(perfil, limites.nucleos_detectados, limites.memoria_bytes);
        println!(
            "tabela {} max {}x{} pixels {} cache {} itens {} MiB threads ate {} panorama {} vagas {} estrelas {} amostra {} java_heap {} MiB",
            perfil.nome(), l.max_largura, l.max_altura, l.max_pixels,
            l.cache_itens, l.cache_bytes / (1024 * 1024), l.threads,
            l.panorama_largura, l.panorama_vagas, l.estrelas,
            l.amostra_lado, l.java_heap_mb
        );
    }
    for (w, h, ceu) in [(256u32, 256u32, false), (512, 256, true), (512, 512, true)] {
        println!(
            "estimativa {}x{} {} {} bytes vivos na geracao, sem cache e sem pacote",
            w, h, if ceu { "ceu" } else { "agua" },
            limites.estimar_bytes_geracao(w, h, ceu)
        );
    }
    0
}

/// Conferencias puras do perfil, do endian e das contas de 32
/// bits. Nao geram textura, entao rodam sem Fortran e no EeePC
/// em menos de um segundo. Devolve o numero de falhas.
fn checar_hardware(checar: &mut dyn FnMut(&str, bool)) {
    let mib = 1024 * 1024u64;
    let eeepc = LimitesHardware::automatico(1, Some(512 * mib), Some((800, 480)));
    checar(
        "perfil EeePC 701 e minimo, 1 thread, cache 8 MiB",
        eeepc.perfil == PerfilHardware::Minimo
            && eeepc.threads == 1
            && eeepc.cache_bytes == 8 * mib
            && eeepc.panorama_vagas == 1
            && eeepc.amostra_lado == 256,
    );
    checar(
        "perfil minimo aceita 512x512 e recusa 1024x1024",
        eeepc.validar_dimensoes(512, 512).is_ok()
            && eeepc.validar_dimensoes(1024, 1024).is_err()
            && eeepc.validar_dimensoes(800, 480).is_ok(),
    );
    let thinkpad = LimitesHardware::automatico(16, Some(32 * 1024 * mib), None);
    checar(
        "perfil ThinkPad P e alto, 4096 e cache 256 MiB",
        thinkpad.perfil == PerfilHardware::Alto
            && thinkpad.validar_dimensoes(4096, 4096).is_ok()
            && thinkpad.cache_bytes == 256 * mib,
    );
    let sparc = LimitesHardware::automatico(2, Some(1024 * mib), None);
    checar(
        "perfil SPARC modesto e baixo, panorama com 2 vagas",
        sparc.perfil == PerfilHardware::Baixo && sparc.panorama_vagas == 2,
    );
    checar(
        "bytes_rgba confere e recusa estouro de 32 bits",
        bytes_rgba(512, 512) == Ok(1024 * 1024)
            && bytes_rgba(16384, 16384).is_err()
            && bytes_rgba(0, 64).is_err()
            && bytes_rgba(4096, 4096) == Ok(64 * 1024 * 1024),
    );
    checar(
        "tela 800x480 analisada e tela invalida recusada",
        analisar_tela("800x480") == Some((800, 480))
            && analisar_tela("abc").is_none(),
    );
    // Pacote little-endian explicito: os bytes do cabecalho sao os
    // mesmos em x86 e em SPARC big-endian, por construcao.
    let textura = Textura {
        pedido: Pedido::novo(Tipo::Agua, 7, 256, 128),
        rgba: vec![10, 20, 30, 255],
        tempo_geracao: std::time::Duration::ZERO,
    };
    let pacote = textura.serializar();
    checar(
        "pacote little-endian explicito, igual em big-endian",
        &pacote[0..4] == b"ISHT"
            && pacote[4..6] == [3, 0]
            && pacote[8..12] == [0, 1, 0, 0]
            && pacote[12..16] == [128, 0, 0, 0]
            && &pacote[52..] == [10, 20, 30, 255],
    );
    checar(
        "estimativa do ceu minimo cabe no orcamento declarado",
        eeepc.estimar_bytes_geracao(512, 256, true) < 8 * mib,
    );
}

/// Smoke rapido para maquina pequena: perfil, endian, contas e
/// uma textura de cada caminho essencial em 128. Sem Fortran,
/// confere o que da e declara a ausencia, sem fingir geracao.
fn comando_smoke_rapido() -> i32 {
    let mut falhas = 0;
    let mut checar = |nome: &str, ok: bool| {
        println!("{} {}", if ok { "ok  " } else { "FALHA" }, nome);
        if !ok {
            falhas += 1;
        }
    };
    println!("{}", limites_atuais().resumo());
    checar_hardware(&mut checar);
    if versao_nucleo() == 0 {
        checar("build sem Fortran declarado, geracao nao fingida", true);
        let recusada = gerar(Pedido::novo(Tipo::Agua, 7, 64, 64));
        checar(
            "geracao sem Fortran recusa limpo com status 99",
            matches!(&recusada, Err(e) if e.contains("sem Fortran")),
        );
    } else {
        checar("versao do nucleo Fortran e 3", versao_nucleo() == 3);
        for tipo in [Tipo::Ceu, Tipo::Agua] {
            match gerar_com_limites(Pedido::novo(tipo, 42, 128, 128), &limites_atuais()) {
                Ok(t) => checar(
                    &format!("{} 128x128 gera buffer completo", tipo.nome()),
                    t.rgba.len() == 128 * 128 * 4
                        && t.rgba.chunks_exact(4).all(|p| p[3] == 255),
                ),
                Err(e) => checar(&format!("{} gera: {e}", tipo.nome()), false),
            }
        }
        // Cache com teto em bytes: duas texturas de 64x64 nao
        // cabem juntas em 20000 bytes, a antiga sai.
        let mut limites = limites_atuais();
        limites.cache_bytes = 20000;
        limites.cache_itens = 128;
        let mut mecanismo = Mecanismo::com_limites(limites);
        let _ = mecanismo.atender(Pedido::novo(Tipo::Agua, 1, 64, 64)).unwrap();
        let _ = mecanismo.atender(Pedido::novo(Tipo::Agua, 2, 64, 64)).unwrap();
        checar(
            "cache respeita teto em bytes com despejo",
            mecanismo.itens_cache() == 1 && mecanismo.bytes_cache() <= 20000,
        );
        // PNG em fluxo: assinatura e IHDR big-endian conferem.
        let textura = gerar(Pedido::novo(Tipo::Agua, 7, 64, 32)).unwrap();
        let caminho = std::env::temp_dir().join("ishtar-smoke-rapido.png");
        let png_ok = escrever_png(&textura, &caminho).is_ok()
            && std::fs::read(&caminho).map(|b| {
                b.len() > 33
                    && &b[0..8] == b"\x89PNG\r\n\x1a\n"
                    && b[16..20] == [0, 0, 0, 64]
                    && b[20..24] == [0, 0, 0, 32]
            }).unwrap_or(false);
        let _ = std::fs::remove_file(&caminho);
        checar("PNG em fluxo com IHDR big-endian 64x32", png_ok);
    }
    if falhas == 0 {
        println!("smoke-rapido: tudo passou");
        0
    } else {
        println!("smoke-rapido: {falhas} falhas");
        1
    }
}

fn comando_smoke() -> i32 {
    let mut falhas = 0;
    let mut checar = |nome: &str, ok: bool| {
        println!("{} {}", if ok { "ok  " } else { "FALHA" }, nome);
        if !ok {
            falhas += 1;
        }
    };

    checar("versao do nucleo Fortran e 3", versao_nucleo() == 3);
    checar_hardware(&mut checar);
    checar("detalhe mundo deterministico e tile alinhado",
        detalhe_mundo(7, 100.0, 200.0, 4.0) == detalhe_mundo(7, 101.0, 203.0, 4.0)
        && detalhe_mundo(7, 100.0, 200.0, 4.0) != detalhe_mundo(7, 500.0, 200.0, 4.0)
        && chave_tile(600.0, 10.0, 512.0) == (1, 0));
    checar("agua duas escalas desliga efeito longe",
        AguaDuasEscalas::por_distancia(2.0, 100.0).particula_poco
        && !AguaDuasEscalas::por_distancia(2.0, 900.0).lamina_labio);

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

    // Serializacao: cabecalho v3 de 52 bytes mais payload, hash confere.
    let pacote = a.serializar();
    checar(
        "pacote tem cabecalho mais payload",
        pacote.len() == 52 + a.rgba.len() && &pacote[0..4] == b"ISHT",
    );
    let hash_pacote = u64::from_le_bytes(pacote[40..48].try_into().unwrap());
    checar("hash do pacote confere", hash_pacote == fnv1a64(&a.rgba));
    checar(
        "payload do pacote e o buffer",
        &pacote[52..] == a.rgba.as_slice(),
    );

    // Compressao sem perda: ida e volta exata nos quatro geradores.
    for tipo in [Tipo::Ceu, Tipo::Agua, Tipo::Iluminacao, Tipo::Classificacao] {
        let t = gerar(Pedido::novo(tipo, 7, 256, 256)).unwrap();
        let comp = comprimir(&t.rgba, 256);
        let volta = descomprimir(&comp, 256, 256).unwrap();
        checar(
            &format!(
                "{} compressao ida e volta exata, {} para {} bytes",
                tipo.nome(),
                t.rgba.len(),
                comp.len()
            ),
            volta == t.rgba && comp.len() < t.rgba.len(),
        );
        let pacote = t.serializar_comprimido();
        checar(
            &format!("{} pacote comprimido menor que o cru", tipo.nome()),
            pacote.len() < t.serializar().len() && pacote[7] == 1,
        );
    }

    // Janela LZ maior que 65535 bytes: anel de ligacoes nao pode
    // mudar a ida e volta, e expansao alem do esperado e recusada
    // antes de crescer o buffer.
    {
        let mut grande = vec![0u8; 256 * 80 * 4];
        for (i, b) in grande.iter_mut().enumerate() {
            *b = ((i / 4) % 251) as u8;
        }
        let comp = comprimir(&grande, 256);
        let volta = descomprimir(&comp, 256, 80).unwrap();
        checar(
            "compressao alem da janela ida e volta exata",
            volta == grande && comp.len() < grande.len(),
        );
        let mut malicioso = vec![127u8];
        malicioso.extend_from_slice(&[7u8; 128]);
        checar(
            "descompressao recusa expansao alem do esperado",
            descomprimir(&malicioso, 1, 1).is_err(),
        );
    }

    // Campos do Enki sinteticos com resposta conhecida.
    {
        let n = 64usize;
        let nn = n * n;
        let mut height = vec![100.0f32; nn];
        let river = vec![0.0f32; nn];
        let temp = vec![0.6f32; nn];
        let humid = vec![0.6f32; nn];
        let mut mask = vec![1u8; nn];
        // Metade esquerda abaixo do mar com agua, direita terra plana.
        for j in 0..n {
            for i in 0..n / 2 {
                height[j * n + i] = -50.0;
            }
        }
        mask[0] = 0;
        let campos = CamposEnki {
            n,
            mundo_m: 28960.0,
            mar_m: 0.0,
            height: &height,
            river: &river,
            temp: &temp,
            humid: &humid,
            mask: &mask,
        };
        let t = gerar_campos(&campos, false, 0.9, 0.7).unwrap();
        let px = |i: usize, j: usize| &t.rgba[(j * n + i) * 4..(j * n + i) * 4 + 4];
        checar("campos Enki: fora da mascara e escuro", px(0, 0)[0] < 30);
        checar(
            "campos Enki: metade submersa e azul de agua",
            px(8, 32)[2] > px(8, 32)[0] + 40,
        );
        checar(
            "campos Enki: terra plana e verde",
            px(56, 32)[1] > px(56, 32)[0] && px(56, 32)[1] > px(56, 32)[2],
        );
        let ti = gerar_campos(&campos, true, 0.9, 0.7).unwrap();
        checar(
            "campos Enki iluminado difere do tipo puro",
            ti.rgba != t.rgba,
        );
        let mut curto = CamposEnki { ..CamposEnki {
            n, mundo_m: 1.0, mar_m: 0.0, height: &height,
            river: &river, temp: &temp, humid: &humid, mask: &mask,
        } };
        curto.height = &height[..10];
        checar(
            "campos Enki com tamanho errado e erro limpo",
            gerar_campos(&curto, false, 0.9, 0.7).is_err(),
        );
        // Superficie da Ishtar sem campo water: metade submersa tem
        // agua no nivel do mar, terra plana fica seca.
        let sup = superficie_agua(&campos).unwrap();
        checar(
            "superficie Ishtar: metade submersa com agua, terra seca sem",
            sup.profundidade[32 * n + 8] > 49.0
                && (sup.nivel[32 * n + 8]).abs() < 0.01
                && sup.profundidade[32 * n + 56] == 0.0,
        );
        let normal = mapa_normal_agua(7, 128, 128, 1.0).unwrap();
        checar(
            "mapa de normais da agua: normal para cima dominante",
            normal.rgba.chunks_exact(4).all(|p| p[1] > 200 && p[3] == 255),
        );
    }

    // Apresentacao das arvores geradas pelo Enki: marcas sinteticas
    // sobre uma base, sem nenhuma logica de espalhamento aqui.
    {
        let base = gerar(Pedido::novo(Tipo::Classificacao, 7, 128, 128)).unwrap();
        let marcas = [
            MarcaArvore { i: 32, j: 32, especie: "PineTree", escala: 1.0 },
            MarcaArvore { i: 64, j: 64, especie: "BirchTree_Autumn", escala: 1.5 },
            MarcaArvore { i: 96, j: 96, especie: "EspecieNovaDoEnki", escala: 1.0 },
        ];
        let com_arvores = desenhar_arvores(base.clone(), &marcas, false);
        let mudados = base
            .rgba
            .chunks_exact(4)
            .zip(com_arvores.rgba.chunks_exact(4))
            .filter(|(a, b)| a != b)
            .count();
        checar(
            &format!("arvores do Enki: marcas mudam pixels da base ({mudados} pixels)"),
            mudados > 0 && com_arvores.rgba.len() == base.rgba.len(),
        );
        let centro = |t: &ishtar::Textura, i: usize, j: usize| {
            let k = (j * 128 + i) * 4;
            [t.rgba[k], t.rgba[k + 1], t.rgba[k + 2]]
        };
        checar(
            "arvores do Enki: centro do PineTree tem a cor da copa",
            centro(&com_arvores, 32, 32) == cor_copa("PineTree")
                && cor_copa("PineTree") == [34, 84, 48],
        );
        checar(
            "arvores do Enki: centro do BirchTree_Autumn tem a cor da copa",
            centro(&com_arvores, 64, 64) == cor_copa("BirchTree_Autumn")
                && cor_copa("BirchTree_Autumn") == [196, 128, 44],
        );
        let conhecidas: std::collections::HashSet<[u8; 3]> = [
            "PineTree",
            "BirchTree",
            "BirchTree_Autumn",
            "CommonTree",
            "PalmTree",
            "Willow",
        ]
        .iter()
        .map(|nome| cor_copa(nome))
        .collect();
        checar(
            "arvores do Enki: seis especies conhecidas, seis cores",
            conhecidas.len() == 6,
        );
        checar(
            "arvores do Enki: especie desconhecida cai na cor padrao",
            centro(&com_arvores, 96, 96) == cor_copa("EspecieNovaDoEnki")
                && cor_copa("EspecieNovaDoEnki") == [128, 160, 96]
                && !conhecidas.contains(&cor_copa("EspecieNovaDoEnki")),
        );
        let fora = desenhar_arvores(
            base.clone(),
            &[
                MarcaArvore { i: 10_000, j: 10_000, especie: "Willow", escala: 1.0 },
                MarcaArvore { i: usize::MAX, j: 0, especie: "Willow", escala: f32::NAN },
                MarcaArvore { i: 0, j: 0, especie: "PalmTree", escala: 2.0 },
            ],
            true,
        );
        checar(
            "arvores do Enki: marca fora da textura nao quebra e fundo atenua",
            fora.rgba.len() == base.rgba.len()
                && centro(&fora, 0, 0) == cor_copa("PalmTree")
                && fora.rgba[(120 * 128 + 120) * 4] <= base.rgba[(120 * 128 + 120) * 4],
        );
    }

    // Os 10 generos de nuvem mais sem nuvem: buffers distintos,
    // nenhum chapado, genero no cabecalho do pacote.
    {
        let mut hashes = std::collections::HashSet::new();
        for genero in GeneroNuvem::todos() {
            let mut pedido = Pedido::novo(Tipo::Ceu, 7, 128, 64);
            pedido.sol_elev = 0.35;
            pedido.sol_azim = 0.7;
            pedido.genero_nuvem = genero;
            let t = gerar(pedido).unwrap();
            let cores: std::collections::HashSet<&[u8]> =
                t.rgba.chunks_exact(4).collect();
            checar(
                &format!(
                    "ceu {} nao e chapado ({} cores)",
                    genero.nome(),
                    cores.len()
                ),
                cores.len() > if genero == GeneroNuvem::Nimbostratus { 8 } else { 50 }
                    && t.rgba.chunks_exact(4).all(|px| px[3] == 255),
            );
            hashes.insert(fnv1a64(&t.rgba));
            let pacote = t.serializar();
            let genero_pacote =
                i32::from_le_bytes(pacote[48..52].try_into().unwrap());
            checar(
                &format!("ceu {} genero no pacote confere", genero.nome()),
                genero_pacote == genero as i32,
            );
        }
        checar(
            "doze ceus, doze buffers distintos",
            hashes.len() == GeneroNuvem::todos().len(),
        );
    }

    // Tempo atmosferico: presets decidem candidatos coexistindo.
    {
        let conv = TempoAtmosferico::preset("convectivo").unwrap();
        let cob = definir_tempo_atm(&conv, 0.9);
        checar(
            &format!("tempo convectivo Cu {:.3} Ci {:.3} Cb {:.3}", cob[8], cob[0], cob[9]),
            (cob[8] - 0.325).abs() < 0.01 && cob[0] > 0.05 && cob[9] == 0.0,
        );
        let frente = TempoAtmosferico::preset("frente").unwrap();
        let cob = definir_tempo_atm(&frente, 0.5);
        checar(
            &format!("tempo frente St {:.3} Sc {:.3} Ns {:.3} As {:.3}", cob[7], cob[6], cob[5], cob[4]),
            cob[7] > 0.5 && cob[6] > 0.5 && cob[5] > 0.5 && cob[4] > 0.5,
        );
        let mut hashes = std::collections::HashSet::new();
        for preset in TempoAtmosferico::presets() {
            let mut pedido = Pedido::novo(Tipo::Ceu, 7, 192, 96);
            pedido.sol_elev = 0.5;
            pedido.sol_azim = 0.7;
            pedido.genero_nuvem = GeneroNuvem::Tempo;
            pedido.tempo_atm = TempoAtmosferico::preset(preset);
            let t = gerar(pedido).unwrap();
            hashes.insert(fnv1a64(&t.rgba));
        }
        checar("cinco presets de tempo, cinco ceus distintos", hashes.len() == 5);
        // Transicao: frente para convectivo em 10 min, Cu anda e
        // estrato segura, tau diferente por genero.
        definir_tempo_atm(&TempoAtmosferico::preset("frente").unwrap(), 0.5);
        let mut troca = TempoAtmosferico::preset("convectivo").unwrap();
        troca.reiniciar = false;
        troca.dt_sim = 600.0;
        let cob = definir_tempo_atm(&troca, 0.9);
        checar(
            &format!("transicao 10 min Cu {:.3} St {:.3}", cob[8], cob[7]),
            cob[8] > 0.15 && cob[7] > 0.4,
        );
        // Cache por balde de tempo: sol mexendo 0,1 grau e estado
        // atmosferico dentro do balde de 60 s acertam o cache;
        // estado avancado 1 h simulada fura e gera ceu novo, que
        // era o relogio acelerado devolvendo a nuvem parada.
        let mut mecanismo = Mecanismo::novo();
        let mut pedido = Pedido::novo(Tipo::Ceu, 7, 192, 96);
        pedido.sol_elev = 0.8727;
        pedido.sol_azim = 0.7;
        pedido.genero_nuvem = GeneroNuvem::Tempo;
        let mut atm = TempoAtmosferico::preset("convectivo").unwrap();
        atm.reiniciar = false;
        pedido.tempo_atm = Some(atm);
        let (a, cache_a) = mecanismo.atender(pedido).unwrap();
        pedido.sol_elev += 0.1f32.to_radians();
        if let Some(t) = &mut pedido.tempo_atm { t.estado_s = 20.0; }
        let (_, cache_b) = mecanismo.atender(pedido).unwrap();
        if let Some(t) = &mut pedido.tempo_atm {
            t.estado_s = 3600.0;
            t.dt_sim = 3600.0;
        }
        let (c, cache_c) = mecanismo.atender(pedido).unwrap();
        checar(
            &format!("cache por balde de tempo, estado avancado gera ceu novo {}", fnv1a64(&c.rgba) != fnv1a64(&a.rgba)),
            !cache_a && cache_b && !cache_c && c.rgba != a.rgba,
        );
        // Teto do cache: 200 pedidos de agua em tempos distintos
        // nao passam de 128 texturas guardadas no perfil alto, e
        // nunca passam do teto em bytes dele.
        let mut mecanismo = Mecanismo::com_perfil(PerfilHardware::Alto);
        for k in 0..200 {
            let mut pedido = Pedido::novo(Tipo::Agua, 7, 64, 64);
            pedido.tempo = k as f32;
            let _ = mecanismo.atender(pedido).unwrap();
        }
        checar(
            &format!("teto do cache do mecanismo {} itens {} bytes", mecanismo.itens_cache(), mecanismo.bytes_cache()),
            mecanismo.itens_cache() <= 128
                && mecanismo.bytes_cache() <= mecanismo.limites().cache_bytes,
        );
    }

    // Astronomia: presets com efemeride conhecida, render
    // distinto por preset, cache do panorama e nuvem opaca
    // escondendo os astros atras dela.
    {
        let noite = definir_astronomia(&Astronomia::preset("noite-limpa").unwrap()).unwrap();
        checar(
            &format!("astronomia noite sol abaixo {:.3} lua acima {:.3} exposicao {:.3}",
                     noite.sois[0].elevacao_rad, noite.luas[0].elevacao_rad,
                     noite.exposicao_fundo),
            noite.sois[0].elevacao_rad < -0.3
                && noite.luas[0].elevacao_rad > 0.3
                && noite.exposicao_fundo > 0.7,
        );
        let dois = definir_astronomia(&Astronomia::preset("dois-sois").unwrap()).unwrap();
        let separacao = (dois.sois[0].direcao.iter()
            .zip(dois.sois[1].direcao.iter())
            .map(|(a, b)| a * b).sum::<f64>()).acos();
        checar(
            &format!("astronomia dois sois separacao {:.3} rad intensidades {:.2} e {:.2}",
                     separacao, dois.sois[0].intensidade,
                     dois.sois[1].intensidade),
            dois.sois.len() == 2 && separacao > 0.1
                && dois.sois.iter().all(|s| s.elevacao_rad > 0.2)
                && dois.exposicao_fundo < 0.1,
        );
        let cheia = definir_astronomia(&Astronomia::preset("lua-cheia").unwrap()).unwrap();
        checar(
            &format!("astronomia lua cheia fase {:.3} elev {:.3}",
                     cheia.luas[0].fase, cheia.luas[0].elevacao_rad),
            cheia.luas[0].fase > 0.93 && cheia.luas[0].elevacao_rad > 0.3,
        );
        let mut hashes = std::collections::HashSet::new();
        for preset in Astronomia::presets() {
            let mut pedido = Pedido::novo(Tipo::Ceu, 7, 256, 128);
            pedido.genero_nuvem = GeneroNuvem::SemNuvem;
            pedido.astronomia = Astronomia::preset(preset);
            let t = gerar(pedido).unwrap();
            hashes.insert(fnv1a64(&t.rgba));
        }
        checar("cinco presets de astronomia, cinco ceus distintos",
               hashes.len() == 5);
        // Cache do panorama: mesma chave gira a fase sem refazer
        // o fundo inercial.
        let (acertos_antes, faltas_antes) = cache_panorama_astros();
        let mut pedido = Pedido::novo(Tipo::Ceu, 7, 256, 128);
        pedido.genero_nuvem = GeneroNuvem::SemNuvem;
        pedido.astronomia = Astronomia::preset("galaxia");
        if let Some(astro) = &mut pedido.astronomia {
            astro.fase_rotacao_rad += 0.4;
        }
        let _ = gerar(pedido).unwrap();
        let (acertos, faltas) = cache_panorama_astros();
        checar(
            &format!("cache panorama astros acertos {acertos_antes} para {acertos} faltas {faltas}"),
            acertos > acertos_antes && faltas == faltas_antes,
        );
        // Nuvem opaca a noite: com e sem astronomia o pixel fica
        // o mesmo, os astros estao atras da nuvem.
        let mut com = Pedido::novo(Tipo::Ceu, 7, 128, 64);
        com.genero_nuvem = GeneroNuvem::Nimbostratus;
        com.astronomia = Astronomia::preset("galaxia");
        let mut sem = com;
        sem.astronomia = None;
        sem.sol_elev = -0.6;
        sem.sol_azim = 2.3;
        // Equivalencia com exposicao fixa e mesma semente, como
        // pede a receita: desligar os astros devolve a imagem.
        std::env::set_var("ISHTAR_EXPOSICAO_FIXA", "1");
        let (a, b) = (gerar(com).unwrap(), gerar(sem).unwrap());
        std::env::remove_var("ISHTAR_EXPOSICAO_FIXA");
        let diferenca = a.rgba.iter().zip(b.rgba.iter())
            .map(|(x, y)| (*x as i32 - *y as i32).abs()).max().unwrap_or(0);
        checar(
            &format!("nuvem opaca esconde astros, diferenca maxima {diferenca}"),
            diferenca <= 4,
        );
        // Dois sois iluminando cumulus difere de um sol so.
        let mut dois_nuvem = Pedido::novo(Tipo::Ceu, 7, 128, 64);
        dois_nuvem.genero_nuvem = GeneroNuvem::Cumulus;
        dois_nuvem.astronomia = Astronomia::preset("dois-sois");
        let t = gerar(dois_nuvem).unwrap();
        checar("dois sois com cumulus gera ceu nao chapado",
               t.rgba.chunks_exact(4).collect::<std::collections::HashSet<_>>().len() > 50);
    }

    // Erros limpos.
    checar(
        "dimensao zero e erro, nao crash",
        gerar(Pedido::novo(Tipo::Ceu, 1, 0, 64)).is_err(),
    );


    // Materiais procedurais: tile, normal, variancia e nucleos.
    {
        let mut hashes = Vec::new();
        for material in Material::todos() {
            let m = gerar_material(material, 7, 256, 256, 8.0).unwrap();
            let cores: std::collections::HashSet<&[u8]> =
                m.cor.rgba.chunks_exact(4).collect();
            // Borda esquerda contra direita e topo contra base:
            // tile periodico fecha sem degrau grande.
            let mut degrau = 0i32;
            for y in 0..256usize {
                for c in 0..3 {
                    let a = m.cor.rgba[(y * 256) * 4 + c] as i32;
                    let b = m.cor.rgba[(y * 256 + 255) * 4 + c] as i32;
                    degrau = degrau.max((a - b).abs());
                }
            }
            let normal_ok = m.normal.rgba.chunks_exact(4).all(|p| {
                let n = [
                    p[0] as f64 / 127.5 - 1.0,
                    p[1] as f64 / 127.5 - 1.0,
                    p[2] as f64 / 127.5 - 1.0,
                ];
                let l = (n[0] * n[0] + n[1] * n[1] + n[2] * n[2]).sqrt();
                (0.92..=1.08).contains(&l) && p[3] == 255
            });
            checar(
                &format!(
                    "material {} textura variada ({} cores), tile degrau {} e normal unitaria",
                    material.nome(), cores.len(), degrau
                ),
                cores.len() > 500 && degrau < 90 && normal_ok,
            );
            hashes.push(fnv1a64(&m.cor.rgba));
        }
        hashes.sort_unstable();
        hashes.dedup();
        checar("materiais distintos entre si", hashes.len() == 9);
        let a = gerar_material(Material::Grama, 7, 128, 128, 8.0).unwrap();
        let b = gerar_material(Material::Grama, 7, 128, 128, 8.0).unwrap();
        checar("material mesma semente, mesmo buffer", a.cor.rgba == b.cor.rgba);
        checar("definir nucleos 1 aplicado", definir_nucleos(1) == 1 && nucleos_atual() == 1);
        // Sem OpenMP o aplicado e 1 serial, declarado, nao falha.
        let aplicado2 = definir_nucleos(2);
        checar(
            &format!("definir nucleos 2 aplicado ou serial sem OpenMP ({aplicado2})"),
            (aplicado2 == 2 && nucleos_atual() == 2)
                || (aplicado2 == 1 && nucleos_atual() == 1),
        );
    }

    if falhas == 0 {
        println!("smoke: tudo passou");
        0
    } else {
        println!("smoke: {falhas} falhas");
        1
    }
}

fn comando_bench() -> i32 {
    let limites = limites_atuais();
    println!("{}", limites.resumo());
    for tipo in [Tipo::Ceu, Tipo::Agua, Tipo::Iluminacao, Tipo::Classificacao] {
        for lado in [256u32, 512, 1024] {
            if limites.validar_dimensoes(lado, lado).is_err() {
                continue;
            }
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
            let exemplo = gerar(Pedido::novo(tipo, 7, lado, lado)).unwrap();
            let inicio_c = Instant::now();
            let comp = comprimir(&exemplo.rgba, lado as usize);
            let tempo_c = inicio_c.elapsed().as_secs_f64() * 1000.0;
            println!(
                "{} {}x{} mediana {:.2} ms min {:.2} ms max {:.2} ms pacote {} bytes comprimido {} bytes ({:.1}%) em {:.2} ms",
                tipo.nome(),
                lado,
                lado,
                tempos[2],
                tempos[0],
                tempos[4],
                pacote_len,
                52 + comp.len(),
                100.0 * (52 + comp.len()) as f64 / pacote_len as f64,
                tempo_c
            );
        }
    }
    let ceu_w = limites.amostra_lado * 2;
    let ceu_h = limites.amostra_lado;
    for genero in GeneroNuvem::todos() {
        let mut tempos = Vec::new();
        for repeticao in 0..3 {
            let mut pedido = Pedido::novo(Tipo::Ceu, 1000 + repeticao, ceu_w, ceu_h);
            pedido.sol_elev = 0.35;
            pedido.sol_azim = 0.7;
            pedido.genero_nuvem = genero;
            let inicio = Instant::now();
            let _ = gerar(pedido).unwrap();
            tempos.push(inicio.elapsed().as_secs_f64() * 1000.0);
        }
        tempos.sort_by(|a, b| a.partial_cmp(b).unwrap());
        println!(
            "ceu {} {}x{} mediana {:.2} ms min {:.2} ms max {:.2} ms",
            genero.nome(), ceu_w, ceu_h,
            tempos[1],
            tempos[0],
            tempos[2]
        );
    }
    // Astronomia: primeira geracao paga o panorama inercial do
    // fundo, as seguintes da mesma chave vem do cache dele.
    for preset in Astronomia::presets() {
        let mut tempos = Vec::new();
        for repeticao in 0..3 {
            let mut pedido = Pedido::novo(Tipo::Ceu, 7, ceu_w, ceu_h);
            pedido.genero_nuvem = GeneroNuvem::SemNuvem;
            pedido.astronomia = Astronomia::preset(preset);
            if let Some(astro) = &mut pedido.astronomia {
                astro.fase_rotacao_rad += repeticao as f64 * 0.1;
            }
            let inicio = Instant::now();
            let _ = gerar(pedido).unwrap();
            tempos.push(inicio.elapsed().as_secs_f64() * 1000.0);
        }
        let (acertos, faltas) = cache_panorama_astros();
        println!(
            "astronomia {} {}x{} primeira {:.2} ms cache panorama {:.2} e {:.2} ms acertos {} faltas {}",
            preset, ceu_w, ceu_h, tempos[0], tempos[1], tempos[2], acertos, faltas
        );
    }
    0
}

/// Um pedido so, do jeito que a interface de gerador chama:
/// ishtar gerar --tipo agua --seed 7 --w 512 --h 512 --tempo 3
///              --sol-elev 0.65 --sol-azim 0.7 --out saida.png
/// Emite linhas PROGRESS fracao etapa, como o motor do Enki, para a
/// interface mostrar barra sem poluir o console.
fn comando_gerar(args: &[String]) -> i32 {
    let mut tipo = Tipo::Agua;
    let mut pedido = Pedido::novo(tipo, 7, 512, 512);
    let mut out = PathBuf::from("saida.png");
    let mut astro_t: Option<f64> = None;
    let mut astro_fase: Option<f64> = None;
    let mut astro_lat: Option<f64> = None;
    let mut astro_ganho_galaxia: Option<f64> = None;
    let mut astro_ganho_nebulosa: Option<f64> = None;
    let mut astro_ganho_estrelas: Option<f64> = None;
    let mut editor_sois: Option<usize> = None;
    let mut editor_luas: Option<usize> = None;
    let mut editor_luar: Option<f64> = None;
    let mut editor_exposicao: Option<f64> = None;
    let mut editor_cor_forte: Option<f64> = None;
    let mut i = 0;
    while i < args.len() {
        let v = args.get(i + 1).cloned().unwrap_or_default();
        let num = |v: &str| v.parse::<f32>().unwrap_or(f32::NAN);
        match args[i].as_str() {
            "--tipo" => match Tipo::de_nome(&v) {
                Some(t) => tipo = t,
                None => {
                    eprintln!("tipo desconhecido {v} (ceu|agua|iluminacao|tipo)");
                    return 2;
                }
            },
            "--seed" => pedido.semente = v.parse().unwrap_or(7),
            "--w" => pedido.largura = v.parse().unwrap_or(0),
            "--h" => pedido.altura = v.parse().unwrap_or(0),
            "--tempo" => pedido.tempo = num(&v),
            "--sol-elev" => pedido.sol_elev = num(&v),
            "--sol-azim" => pedido.sol_azim = num(&v),
            "--genero" => match GeneroNuvem::de_nome(&v) {
                Some(g) => pedido.genero_nuvem = g,
                None => {
                    eprintln!("genero desconhecido {v} (sem-nuvem|cirrus|cirrocumulus|cirrostratus|altocumulus|altostratus|nimbostratus|stratocumulus|stratus|cumulus|cumulonimbus|tempo)");
                    return 2;
                }
            },
            "--tempo-atm" => match TempoAtmosferico::preset(&v) {
                Some(t) => {
                    pedido.genero_nuvem = GeneroNuvem::Tempo;
                    pedido.tempo_atm = Some(t);
                }
                None => {
                    eprintln!("preset de tempo desconhecido {v} (convectivo|tempestade|frente|cirrus|limpo)");
                    return 2;
                }
            },
            "--temp" => if let Some(t) = &mut pedido.tempo_atm { t.temp_c = num(&v) as f64; },
            "--ur-baixa" => if let Some(t) = &mut pedido.tempo_atm { t.ur[0] = num(&v) as f64; },
            "--ur-media" => if let Some(t) = &mut pedido.tempo_atm { t.ur[1] = num(&v) as f64; },
            "--ur-alta" => if let Some(t) = &mut pedido.tempo_atm { t.ur[2] = num(&v) as f64; },
            "--cape" => if let Some(t) = &mut pedido.tempo_atm { t.cape = num(&v) as f64; },
            "--subida" => if let Some(t) = &mut pedido.tempo_atm { t.subida = num(&v) as f64; },
            "--dt-sim" => if let Some(t) = &mut pedido.tempo_atm { t.dt_sim = num(&v) as f64; t.reiniciar = false; },
            "--astronomia" => match Astronomia::preset(&v) {
                Some(a) => pedido.astronomia = Some(a),
                None => {
                    eprintln!("preset de astronomia desconhecido {v} ({})",
                              Astronomia::presets().join("|"));
                    return 2;
                }
            },
            "--astro-t" => astro_t = v.parse().ok(),
            "--astro-fase" => astro_fase = v.parse().ok(),
            "--astro-lat" => astro_lat = v.parse().ok(),
            "--astro-ganho-galaxia" => astro_ganho_galaxia = v.parse().ok(),
            "--astro-ganho-nebulosa" => astro_ganho_nebulosa = v.parse().ok(),
            "--astro-ganho-estrelas" => astro_ganho_estrelas = v.parse().ok(),
            "--sois" => editor_sois = v.parse().ok(),
            "--luas" => editor_luas = v.parse().ok(),
            "--ganho-luar" => editor_luar = v.parse().ok(),
            "--exposicao" => editor_exposicao = v.parse().ok(),
            "--cor-forte" => editor_cor_forte = v.parse().ok(),
            "--out" => out = PathBuf::from(&v),
            outro => {
                eprintln!("opcao desconhecida {outro}");
                return 2;
            }
        }
        i += 2;
    }
    pedido.tipo = tipo;
    if let Some(astro) = &mut pedido.astronomia {
        if let Some(v) = astro_t { astro.t_dias = v; }
        if let Some(v) = astro_fase { astro.fase_rotacao_rad = v; }
        if let Some(v) = astro_lat { astro.latitude_rad = v; }
        if let Some(v) = astro_ganho_galaxia { astro.ganho_galaxia = v; }
        if let Some(v) = astro_ganho_nebulosa { astro.ganho_nebulosa = v; }
        if let Some(v) = astro_ganho_estrelas { astro.ganho_estrelas = v; }
        let n_sois = editor_sois.unwrap_or(astro.n_sois);
        let n_luas = editor_luas.unwrap_or(astro.n_luas);
        *astro = astro.com_quantidades(n_sois, n_luas);
        if let Some(v) = editor_luar { astro.ganho_luar = v; }
        if let Some(v) = editor_exposicao { astro.exposicao = v; }
        if let Some(v) = editor_cor_forte { astro.cor_forte = v; }
        astro.validar_editor();
    }
    // as mesmas faixas que a interface impoe nos spinners, conferidas
    // aqui tambem: interface nao e fronteira de confianca
    let faixa = |nome: &str, x: f32, min: f32, max: f32| -> Result<(), String> {
        if x.is_finite() && (min..=max).contains(&x) {
            Ok(())
        } else {
            Err(format!("{nome} fora da faixa {min}..{max}: {x}"))
        }
    };
    let validacao = faixa("tempo", pedido.tempo, 0.0, 3600.0)
        .and_then(|_| faixa("sol-elev", pedido.sol_elev, -0.2, 1.6))
        .and_then(|_| faixa("sol-azim", pedido.sol_azim, 0.0, std::f32::consts::TAU));
    if let Err(e) = validacao {
        eprintln!("{e}");
        return 2;
    }
    if pedido.largura < 16 || pedido.altura < 16 {
        eprintln!("tamanho abaixo do minimo 16: {}x{}", pedido.largura, pedido.altura);
        return 2;
    }
    if let Err(e) = limites_atuais().validar_dimensoes(pedido.largura, pedido.altura) {
        eprintln!("{e}");
        return 2;
    }
    println!("PROGRESS 0.10 gerando {}", tipo.nome());
    let textura = match gerar_com_limites(pedido, &limites_atuais()) {
        Ok(t) => t,
        Err(e) => {
            eprintln!("falha gerando {}: {e}", tipo.nome());
            return 1;
        }
    };
    println!("PROGRESS 0.80 escrevendo {}", out.display());
    if let Some(pai) = out.parent() {
        if !pai.as_os_str().is_empty() {
            let _ = std::fs::create_dir_all(pai);
        }
    }
    if let Err(e) = escrever_png(&textura, &out) {
        eprintln!("falha escrevendo {}: {e}", out.display());
        return 1;
    }
    let pacote = textura.serializar();
    let comprimido = textura.serializar_comprimido();
    println!("PROGRESS 1.00 pronto");
    println!(
        "{} {}x{} semente {} tempo {:.2} sol {:.2}/{:.2} genero {} geracao {:.2} ms pacote {} bytes comprimido {} bytes hash {:016x}",
        out.display(),
        textura.pedido.largura,
        textura.pedido.altura,
        textura.pedido.semente,
        textura.pedido.tempo,
        textura.pedido.sol_elev,
        textura.pedido.sol_azim,
        textura.pedido.genero_nuvem.nome(),
        textura.tempo_geracao.as_secs_f64() * 1000.0,
        pacote.len(),
        comprimido.len(),
        fnv1a64(&textura.rgba),
    );
    0
}

/// Amostras de material: cor e normal de um material ou de
/// todos, tile periodico pronto para repetir no terreno.
fn comando_material(args: &[String]) -> i32 {
    let mut nome = "todos".to_string();
    let mut seed = 7i64;
    let mut lado = limites_atuais().amostra_lado;
    let mut escala = 8.0f32;
    let mut dir = PathBuf::from("amostras/materiais");
    let mut i = 0;
    while i < args.len() {
        let v = args.get(i + 1).cloned().unwrap_or_default();
        match args[i].as_str() {
            "--material" => nome = v,
            "--seed" => seed = v.parse().unwrap_or(7),
            "--lado" => lado = v.parse().unwrap_or(512),
            "--escala" => escala = v.parse().unwrap_or(8.0),
            "--out" => dir = PathBuf::from(v),
            outro => {
                eprintln!("opcao desconhecida {outro}");
                return 2;
            }
        }
        i += 2;
    }
    if let Err(e) = std::fs::create_dir_all(&dir) {
        eprintln!("nao consegui criar {}: {e}", dir.display());
        return 1;
    }
    let lista: Vec<Material> = if nome == "todos" {
        Material::todos().to_vec()
    } else {
        match Material::de_nome(&nome) {
            Some(m) => vec![m],
            None => {
                eprintln!("material desconhecido {nome}");
                return 2;
            }
        }
    };
    for material in lista {
        match gerar_material_com_limites(material, seed, lado, lado, escala, &limites_atuais()) {
            Ok(m) => {
                let cor = dir.join(format!("{}.png", material.nome()));
                let normal = dir.join(format!("{}-normal.png", material.nome()));
                if let Err(e) = escrever_png(&m.cor, &cor)
                    .and_then(|_| escrever_png(&m.normal, &normal))
                {
                    eprintln!("falha escrevendo material: {e}");
                    return 1;
                }
                println!(
                    "material {} {}x{} escala {:.1} m geracao {:.2} ms hash {:016x} -> {} {}",
                    material.nome(), lado, lado, escala,
                    m.cor.tempo_geracao.as_secs_f64() * 1000.0,
                    fnv1a64(&m.cor.rgba), cor.display(), normal.display()
                );
            }
            Err(e) => {
                eprintln!("falha gerando material: {e}");
                return 1;
            }
        }
    }
    0
}

/// Lista os geradores para a interface montar o combo, como o
/// `enki species` monta o da aba Natureza: nome|descricao.
fn comando_tipos() -> i32 {
    for (nome, desc) in [
        ("ceu", "Ceu: atmosfera esferica, ozonio e nuvem volumetrica por genero"),
        ("agua", "Agua: ondas com dispersao, Fresnel e especular GGX"),
        ("iluminacao", "Iluminacao: tipo com BRDF difusa de Lambert"),
        ("tipo", "Tipo: classificacao procedural de bioma"),
    ] {
        println!("{nome}|{desc}");
    }
    0
}

/// Lista os generos de nuvem para a interface montar o combo:
/// nome|descricao.
fn comando_generos() -> i32 {
    for (nome, desc) in [
        ("sem-nuvem", "Sem nuvem: so a atmosfera"),
        ("cirrus", "Cirrus: 8 a 9 km, fino e fibroso"),
        ("cirrocumulus", "Cirrocumulus: 7 a 7,3 km, graos altos"),
        ("cirrostratus", "Cirrostratus: 7 a 9 km, veu alto"),
        ("altocumulus", "Altocumulus: 4 a 4,4 km, carneirinhos"),
        ("altostratus", "Altostratus: 3 a 5 km, camada media"),
        ("nimbostratus", "Nimbostratus: 1 a 4 km, chuva continua"),
        ("stratocumulus", "Stratocumulus: 1 a 1,5 km, rolos baixos"),
        ("stratus", "Stratus: 0,3 a 0,7 km, nevoeiro em camada"),
        ("cumulus", "Cumulus: 1 a 2,5 km, nuvens de bom tempo"),
        ("cumulonimbus", "Cumulonimbus: 1 a 12 km, torre de tempestade"),
        ("tempo", "Tempo: generos candidatos pelo tempo atmosferico"),
    ] {
        println!("{nome}|{desc}");
    }
    0
}

/// Parametros do gerador para a aba Avancado da interface, no formato
/// do `enki params`: grupo|chave|tipo|padrao.
fn comando_params() -> i32 {
    for linha in [
        "geracao|seed|inteiro|7",
        "geracao|largura|inteiro|512",
        "geracao|altura|inteiro|512",
        "agua|tempo|decimal|0.0",
        "sol|sol_elev|decimal|0.9",
        "sol|sol_azim|decimal|0.7",
        "nuvem|genero|texto|cumulus",
        "tempo|preset|texto|convectivo",
        "astronomia|preset|texto|noite-limpa",
        "astronomia|t_dias|decimal|80.0",
        "astronomia|fase_rotacao|decimal|0.0",
        "astronomia|ganho_galaxia|decimal|0.035",
        "tempo|temp_c|decimal|30.0",
        "tempo|ur_baixa|decimal|0.65",
        "tempo|cape|decimal|600.0",
        "hardware|perfil|texto|auto",
        "hardware|threads|inteiro|0",
        "hardware|memoria_mb|inteiro|0",
        "hardware|max_pixels|inteiro|0",
        "hardware|cache_mb|inteiro|0",
    ] {
        println!("{linha}");
    }
    0
}

/// Lista os presets de astronomia para a interface montar o
/// combo: nome|descricao.
fn comando_astronomia_presets() -> i32 {
    for (nome, desc) in [
        ("nenhuma", "Sem astronomia: um sol pela elevacao e azimute"),
        ("noite-limpa", "Noite limpa: estrelas, galaxia fraca e lua"),
        ("dois-sois", "Dois sois: par apertado em orbita de Kepler"),
        ("lua-cheia", "Lua cheia: esfera iluminada oposta ao sol"),
        ("galaxia", "Galaxia: faixa, nebulosas e estrelas fortes"),
        ("por-do-sol-lua", "Por do sol com lua subindo no outro lado"),
    ] {
        println!("{nome}|{desc}");
    }
    0
}

fn main() {
    // Opcoes globais de hardware, aceitas antes ou depois do
    // comando, para a interface e o shell chamarem do mesmo
    // jeito: --perfil minimo|baixo|equilibrado|alto|auto,
    // --threads N, --memoria-mb N e --tela 800x480. O resto dos
    // argumentos segue para o comando, sem essas opcoes.
    let brutos: Vec<String> = std::env::args().skip(1).collect();
    let mut args: Vec<String> = Vec::new();
    let mut perfil: Option<PerfilHardware> = None;
    let mut threads: Option<usize> = None;
    let mut memoria_mb: Option<u64> = None;
    let mut tela: Option<(u32, u32)> = None;
    let mut i = 0;
    while i < brutos.len() {
        let valor = brutos.get(i + 1).cloned().unwrap_or_default();
        match brutos[i].as_str() {
            "--perfil" => {
                if valor != "auto" {
                    match PerfilHardware::de_nome(&valor) {
                        Some(p) => perfil = Some(p),
                        None => {
                            eprintln!("perfil desconhecido {valor} (minimo|baixo|equilibrado|alto|auto)");
                            std::process::exit(2);
                        }
                    }
                }
                i += 2;
            }
            "--threads" => {
                threads = valor.parse().ok();
                i += 2;
            }
            "--memoria-mb" => {
                memoria_mb = valor.parse().ok();
                i += 2;
            }
            "--tela" => {
                tela = analisar_tela(&valor);
                if tela.is_none() {
                    eprintln!("tela invalida {valor}, esperado 800x480");
                    std::process::exit(2);
                }
                i += 2;
            }
            _ => {
                args.push(brutos[i].clone());
                i += 1;
            }
        }
    }
    // Aplica threads e tetos do panorama no nucleo antes de
    // qualquer geracao. Comandos de lista tambem aplicam, sem
    // custo, para o relatorio de hardware sair coerente.
    definir_limites(LimitesHardware::detectar_com(perfil, threads, tela, memoria_mb));
    let codigo = match args.first().map(|s| s.as_str()) {
        Some("amostras") => comando_amostras(args.get(1).map(|s| s.as_str()).unwrap_or("amostras")),
        Some("amostras-astronomia") => comando_amostras_astronomia(args.get(1).map(|s| s.as_str()).unwrap_or("amostras/astronomia")),
        Some("astronomia") => comando_astronomia(&args[1..]),
        Some("astronomia-presets") => comando_astronomia_presets(),
        Some("gerar") => comando_gerar(&args[1..]),
        Some("hardware") => comando_hardware(),
        Some("material") => comando_material(&args[1..]),
        Some("tipos") => comando_tipos(),
        Some("generos") => comando_generos(),
        Some("params") => comando_params(),
        Some("smoke") => comando_smoke(),
        Some("smoke-rapido") => comando_smoke_rapido(),
        Some("bench") => comando_bench(),
        _ => {
            eprintln!("uso: ishtar [--perfil minimo|baixo|equilibrado|alto|auto] [--threads N] [--memoria-mb N] [--tela 800x480] comando");
            eprintln!("     ishtar gerar --tipo ceu|agua|iluminacao|tipo [--seed N] [--w N] [--h N] [--tempo S] [--sol-elev R] [--sol-azim R] [--genero nome] [--tempo-atm preset] [--astronomia preset] [--astro-t DIAS] [--astro-fase R] [--astro-lat R] [--out saida.png]");
            eprintln!("     ishtar amostras [dir] | amostras-astronomia [dir] | astronomia [--preset nome] [--t DIAS] [--fase R] [--lat R] | astronomia-presets | material [--material nome|todos] | tipos | generos | params | hardware | smoke | smoke-rapido | bench");
            eprintln!("     ambiente: ISHTAR_PERFIL, ISHTAR_THREADS, ISHTAR_MEMORIA_MB, ISHTAR_TELA, ISHTAR_MAX_PIXELS, ISHTAR_CACHE_MB, ISHTAR_SEM_OPENMP");
            2
        }
    };
    std::process::exit(codigo);
}
