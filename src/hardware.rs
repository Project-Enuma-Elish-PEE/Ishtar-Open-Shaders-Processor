//! Perfil de hardware adaptativo, CPU somente.
//!
//! A Ishtar precisa rodar do Asus EeePC 701 (Celeron M de um nucleo,
//! 512 MiB, x86 de 32 bits, tela 800x480) ate um ThinkPad P recente,
//! passando por SPARC de 32 e 64 bits em big-endian. Nenhum caminho
//! aqui pede GPU. O perfil decide teto de resolucao, bytes do cache,
//! threads do OpenMP, tamanho e vagas do panorama de astronomia e
//! tamanho das amostras. Quem chama a biblioteca continua podendo
//! pedir o perfil alto de forma explicita.
//!
//! Deteccao, nesta ordem: variaveis de ambiente declaradas, limite
//! de memoria do cgroup, memoria total do Linux em /proc/meminfo,
//! tela declarada e numero de nucleos. Sem memoria detectada, como
//! no Solaris, o padrao e equilibrado em 64 bits e baixo em 32 bits,
//! e o ambiente manda. Variaveis:
//!
//!   ISHTAR_PERFIL=minimo|baixo|equilibrado|alto|auto
//!   ISHTAR_THREADS=N            tambem aceita OMP_NUM_THREADS
//!   ISHTAR_MEMORIA_MB=N         teto ou simulacao da memoria
//!   ISHTAR_MAX_LADO=N           maior lado aceito pela CLI
//!   ISHTAR_MAX_PIXELS=N         maior area aceita pela CLI
//!   ISHTAR_CACHE_MB=N           teto em bytes do cache do mecanismo
//!   ISHTAR_CACHE_ITENS=N        teto em itens do cache
//!   ISHTAR_PANORAMA_LARGURA=N   largura maxima do panorama
//!   ISHTAR_PANORAMA_VAGAS=N     vagas do cache do panorama, 1 a 4
//!   ISHTAR_ESTRELAS=N           teto de estrelas do panorama
//!   ISHTAR_TELA=800x480         tela pequena forca o perfil minimo
//!   ISHTAR_SEM_OPENMP=1         uma thread, mesmo com OpenMP no build

use std::sync::Mutex;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PerfilHardware {
    /// EeePC 701 e equivalentes: 512 MiB, um nucleo, tela 800x480.
    Minimo,
    /// Maquina antiga ou SPARC modesto: ate cerca de 2 GiB.
    Baixo,
    /// Maquina comum atual.
    Equilibrado,
    /// ThinkPad P e servidor: teto historico da Ishtar.
    Alto,
}

impl PerfilHardware {
    pub fn nome(self) -> &'static str {
        match self {
            PerfilHardware::Minimo => "minimo",
            PerfilHardware::Baixo => "baixo",
            PerfilHardware::Equilibrado => "equilibrado",
            PerfilHardware::Alto => "alto",
        }
    }
    pub fn de_nome(nome: &str) -> Option<PerfilHardware> {
        match nome.trim().to_ascii_lowercase().as_str() {
            "minimo" | "eeepc" | "eee-pc" | "701" => Some(PerfilHardware::Minimo),
            "baixo" | "sparc" | "ultrasparc" => Some(PerfilHardware::Baixo),
            "equilibrado" | "medio" => Some(PerfilHardware::Equilibrado),
            "alto" | "thinkpad-p" | "servidor" => Some(PerfilHardware::Alto),
            _ => None,
        }
    }
    pub fn todos() -> [PerfilHardware; 4] {
        [
            PerfilHardware::Minimo,
            PerfilHardware::Baixo,
            PerfilHardware::Equilibrado,
            PerfilHardware::Alto,
        ]
    }
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct LimitesHardware {
    pub perfil: PerfilHardware,
    /// Memoria usada na decisao, quando detectada ou declarada.
    pub memoria_bytes: Option<u64>,
    pub nucleos_detectados: usize,
    pub threads: usize,
    pub max_largura: u32,
    pub max_altura: u32,
    pub max_pixels: u64,
    pub cache_itens: usize,
    pub cache_bytes: u64,
    pub panorama_largura: u32,
    pub panorama_vagas: usize,
    pub estrelas: usize,
    /// Lado das amostras geradas pelo comando amostras.
    pub amostra_lado: u32,
    /// Heap sugerido para a interface Java, em MiB.
    pub java_heap_mb: u32,
    pub tela: Option<(u32, u32)>,
}

const MIB: u64 = 1024 * 1024;

impl LimitesHardware {
    /// Tabela do perfil, sem ler ambiente nem sistema.
    pub fn do_perfil(perfil: PerfilHardware, nucleos: usize, memoria_bytes: Option<u64>) -> Self {
        let nucleos = nucleos.max(1);
        let (max_largura, max_altura, max_pixels, cache_itens, cache_mb,
             teto_threads, panorama_largura, panorama_vagas, estrelas,
             amostra_lado, java_heap_mb) = match perfil {
            // 512x512 RGBA sao 1 MiB. O ceu guarda mais 3 MiB de
            // radiancia real32 durante a geracao. Cache de 8 MiB
            // deixa o processo Rust e Fortran perto de 32 MiB e a
            // interface Java com heap de 96 MiB, folga real nos
            // 512 MiB do EeePC 701 com sistema e janela abertos.
            // Minimo aceita a propria tela do 701, 800x480, e
            // 512x512, mas nao os dois tetos ao mesmo tempo.
            PerfilHardware::Minimo =>
                (800, 512, 800 * 480, 4, 8, 1, 512, 1, 2500, 256, 96),
            PerfilHardware::Baixo =>
                (1024, 1024, 1024 * 1024, 16, 32, 4, 768, 2, 5000, 384, 192),
            PerfilHardware::Equilibrado =>
                (4096, 4096, 4096 * 2048, 64, 128, 16, 1024, 4, 9000, 512, 512),
            PerfilHardware::Alto =>
                (4096, 4096, 4096 * 4096, 128, 256, 64, 1024, 4, 9000, 512, 1024),
        };
        LimitesHardware {
            perfil,
            memoria_bytes,
            nucleos_detectados: nucleos,
            threads: nucleos.min(teto_threads),
            max_largura,
            max_altura,
            max_pixels,
            cache_itens,
            cache_bytes: cache_mb * MIB,
            panorama_largura,
            panorama_vagas,
            estrelas,
            amostra_lado,
            java_heap_mb,
            tela: None,
        }
    }

    /// Perfil automatico a partir de memoria e nucleos ja conhecidos.
    /// Funcao pura, para o smoke conferir a tabela sem depender da
    /// maquina que roda o teste.
    pub fn automatico(nucleos: usize, memoria_bytes: Option<u64>, tela: Option<(u32, u32)>) -> Self {
        let perfil = if let Some((w, h)) = tela {
            if w <= 800 && h <= 480 {
                PerfilHardware::Minimo
            } else {
                perfil_por_memoria(memoria_bytes)
            }
        } else {
            perfil_por_memoria(memoria_bytes)
        };
        let mut limites = Self::do_perfil(perfil, nucleos, memoria_bytes);
        limites.tela = tela;
        limites
    }

    /// Deteccao completa: sistema mais variaveis de ambiente.
    pub fn detectar() -> Self {
        let nucleos = std::thread::available_parallelism()
            .map(|n| n.get())
            .unwrap_or(1);
        let mut memoria = memoria_detectada_bytes();
        if let Some(mb) = env_u64("ISHTAR_MEMORIA_MB").or_else(|| env_u64("ISHTAR_RAM_MB")) {
            let declarada = mb.saturating_mul(MIB);
            memoria = Some(match memoria {
                Some(detectada) => detectada.min(declarada),
                None => declarada,
            });
        }
        let tela = std::env::var("ISHTAR_TELA").ok().and_then(|v| analisar_tela(&v));
        let perfil_env = std::env::var("ISHTAR_PERFIL").unwrap_or_default();
        let mut limites = match PerfilHardware::de_nome(&perfil_env) {
            Some(perfil) => {
                let mut l = Self::do_perfil(perfil, nucleos, memoria);
                l.tela = tela;
                l
            }
            None => Self::automatico(nucleos, memoria, tela),
        };
        limites.aplicar_ambiente();
        limites
    }

    /// Deteccao com sobreposicoes da CLI por cima do ambiente.
    /// Perfil da CLI reconstroi a tabela e reaplica as variaveis
    /// especificas, para ISHTAR_CACHE_MB continuar valendo.
    pub fn detectar_com(
        perfil: Option<PerfilHardware>,
        threads: Option<usize>,
        tela: Option<(u32, u32)>,
        memoria_mb: Option<u64>,
    ) -> Self {
        let mut limites = Self::detectar();
        if let Some(perfil) = perfil {
            let tela_atual = limites.tela;
            limites = Self::do_perfil(
                perfil,
                limites.nucleos_detectados,
                limites.memoria_bytes,
            );
            limites.tela = tela_atual;
            limites.aplicar_ambiente();
        }
        if let Some(mb) = memoria_mb {
            limites.memoria_bytes = Some(mb.saturating_mul(MIB));
            if perfil.is_none() {
                let automatico = Self::automatico(
                    limites.nucleos_detectados,
                    limites.memoria_bytes,
                    tela.or(limites.tela),
                );
                limites = automatico;
                limites.aplicar_ambiente();
            }
        }
        if let Some(tela) = tela {
            limites.tela = Some(tela);
            if perfil.is_none() && tela.0 <= 800 && tela.1 <= 480 {
                let memoria = limites.memoria_bytes;
                let nucleos = limites.nucleos_detectados;
                limites = Self::do_perfil(PerfilHardware::Minimo, nucleos, memoria);
                limites.tela = Some(tela);
                limites.aplicar_ambiente();
            }
        }
        if let Some(n) = threads {
            if n >= 1 {
                limites.threads = n.min(256);
            }
        }
        limites
    }

    fn aplicar_ambiente(&mut self) {
        if let Some(n) = env_u64("ISHTAR_THREADS")
            .or_else(|| std::env::var("OMP_NUM_THREADS").ok().and_then(|v| {
                v.split(',').next().and_then(|p| p.trim().parse::<u64>().ok())
            }))
        {
            if n >= 1 {
                self.threads = (n as usize).min(256);
            }
        }
        if env_ligado("ISHTAR_SEM_OPENMP") {
            self.threads = 1;
        }
        if let Some(n) = env_u64("ISHTAR_MAX_LADO") {
            if n >= 16 {
                self.max_largura = (n.min(16384)) as u32;
                self.max_altura = self.max_largura;
            }
        }
        if let Some(n) = env_u64("ISHTAR_MAX_PIXELS") {
            if n >= 256 {
                self.max_pixels = n;
            }
        }
        if let Some(n) = env_u64("ISHTAR_CACHE_MB") {
            self.cache_bytes = n.saturating_mul(MIB);
        }
        if let Some(n) = env_u64("ISHTAR_CACHE_ITENS") {
            self.cache_itens = (n as usize).min(4096);
        }
        if let Some(n) = env_u64("ISHTAR_PANORAMA_LARGURA") {
            self.panorama_largura = n.clamp(128, 4096) as u32;
        }
        if let Some(n) = env_u64("ISHTAR_PANORAMA_VAGAS") {
            self.panorama_vagas = (n as usize).clamp(1, 4);
        }
        if let Some(n) = env_u64("ISHTAR_ESTRELAS") {
            self.estrelas = (n as usize).min(60000);
        }
    }

    pub fn validar_dimensoes(&self, largura: u32, altura: u32) -> Result<(), String> {
        if largura == 0 || altura == 0 {
            return Err("dimensao zero".to_string());
        }
        let pixels = largura as u64 * altura as u64;
        if largura > self.max_largura || altura > self.max_altura || pixels > self.max_pixels {
            return Err(format!(
                "tamanho {}x{} acima do perfil {} (lado maximo {}, pixels maximos {}). \
                 Suba o perfil com --perfil alto ou ISHTAR_PERFIL=alto, ou declare \
                 ISHTAR_MAX_PIXELS, se a maquina aguentar",
                largura, altura, self.perfil.nome(),
                self.max_largura.max(self.max_altura), self.max_pixels
            ));
        }
        Ok(())
    }

    /// Estimativa honesta dos bytes vivos durante uma geracao:
    /// RGBA de saida, buffer de radiancia do ceu em real32 quando
    /// for ceu, e o panorama de astronomia quando ele couber na
    /// conta. Nao inclui o cache do mecanismo nem a copia do
    /// pacote, que sao tetos separados e declarados.
    pub fn estimar_bytes_geracao(&self, largura: u32, altura: u32, ceu: bool) -> u64 {
        let pixels = largura as u64 * altura as u64;
        let mut total = pixels.saturating_mul(4);
        if ceu {
            total = total.saturating_add(pixels.saturating_mul(12));
            let pano = self.panorama_largura as u64;
            total = total.saturating_add(
                pano.saturating_mul(pano / 2).saturating_mul(3 * 4)
                    .saturating_mul(self.panorama_vagas as u64),
            );
        }
        total
    }

    /// Linha unica e estavel para CLI, log e smoke. Sem travessao.
    pub fn resumo(&self) -> String {
        let memoria = match self.memoria_bytes {
            Some(b) => format!("{} MiB", b / MIB),
            None => "desconhecida".to_string(),
        };
        let tela = match self.tela {
            Some((w, h)) => format!("{w}x{h}"),
            None => "desconhecida".to_string(),
        };
        format!(
            "perfil {} memoria {} nucleos {} threads {} max {}x{} pixels {} \
             cache {} itens {} MiB panorama {}x{} vagas {} estrelas {} \
             amostra {} java_heap {} MiB tela {} arch {} os {} ponteiro {} bits endian {}",
            self.perfil.nome(), memoria, self.nucleos_detectados, self.threads,
            self.max_largura, self.max_altura, self.max_pixels,
            self.cache_itens, self.cache_bytes / MIB,
            self.panorama_largura, self.panorama_largura / 2,
            self.panorama_vagas, self.estrelas, self.amostra_lado,
            self.java_heap_mb, tela,
            std::env::consts::ARCH, std::env::consts::OS,
            std::mem::size_of::<usize>() * 8,
            if cfg!(target_endian = "big") { "big" } else { "little" },
        )
    }
}

fn perfil_por_memoria(memoria_bytes: Option<u64>) -> PerfilHardware {
    match memoria_bytes {
        Some(b) if b <= 768 * MIB => PerfilHardware::Minimo,
        Some(b) if b <= 2 * 1024 * MIB => PerfilHardware::Baixo,
        Some(b) if b <= 16 * 1024 * MIB => PerfilHardware::Equilibrado,
        Some(_) => PerfilHardware::Alto,
        // Sem leitura de memoria, como no Solaris com SPARC: 32 bits
        // comeca baixo, 64 bits comeca equilibrado. ISHTAR_PERFIL e
        // ISHTAR_MEMORIA_MB corrigem sem recompilar.
        None if std::mem::size_of::<usize>() < 8 => PerfilHardware::Baixo,
        None => PerfilHardware::Equilibrado,
    }
}

fn env_u64(nome: &str) -> Option<u64> {
    std::env::var(nome).ok()?.trim().parse::<u64>().ok()
}

fn env_ligado(nome: &str) -> bool {
    matches!(
        std::env::var(nome).unwrap_or_default().trim(),
        "1" | "true" | "sim" | "yes"
    )
}

pub fn analisar_tela(texto: &str) -> Option<(u32, u32)> {
    let (w, h) = texto.trim().split_once(['x', 'X'])?;
    let w: u32 = w.trim().parse().ok()?;
    let h: u32 = h.trim().parse().ok()?;
    if w == 0 || h == 0 {
        None
    } else {
        Some((w, h))
    }
}

/// Memoria total do Linux, limitada pelo cgroup quando ele declara
/// um teto menor. Vale em x86, SPARC e qualquer Linux com /proc.
/// Outros sistemas devolvem None e o ambiente decide.
fn memoria_detectada_bytes() -> Option<u64> {
    let mut total: Option<u64> = None;
    if let Ok(texto) = std::fs::read_to_string("/proc/meminfo") {
        for linha in texto.lines() {
            if let Some(resto) = linha.strip_prefix("MemTotal:") {
                if let Some(kb) = resto.split_whitespace().next()
                    .and_then(|v| v.parse::<u64>().ok())
                {
                    total = Some(kb.saturating_mul(1024));
                }
                break;
            }
        }
    }
    for caminho in [
        "/sys/fs/cgroup/memory.max",
        "/sys/fs/cgroup/memory/memory.limit_in_bytes",
    ] {
        if let Ok(texto) = std::fs::read_to_string(caminho) {
            let texto = texto.trim();
            if texto != "max" {
                if let Ok(limite) = texto.parse::<u64>() {
                    // O cgroup v1 usa um numero enorme para sem teto.
                    if limite > 0 && limite < (1u64 << 62) {
                        total = Some(match total {
                            Some(t) => t.min(limite),
                            None => limite,
                        });
                    }
                }
            }
        }
    }
    total
}

static PERFIL_ATUAL: Mutex<Option<LimitesHardware>> = Mutex::new(None);

/// Limites vigentes neste processo. Detecta na primeira chamada e
/// guarda, para o cache e a CLI concordarem entre si.
pub fn limites_atuais() -> LimitesHardware {
    let mut guarda = PERFIL_ATUAL.lock().unwrap_or_else(|e| e.into_inner());
    if guarda.is_none() {
        *guarda = Some(LimitesHardware::detectar());
    }
    guarda.unwrap()
}

/// Troca os limites vigentes, por exemplo a partir de --perfil na
/// CLI, e aplica threads e panorama no nucleo Fortran. Devolve os
/// limites aplicados. Chamadas repetidas valem, a ultima manda.
pub fn definir_limites(limites: LimitesHardware) -> LimitesHardware {
    {
        let mut guarda = PERFIL_ATUAL.lock().unwrap_or_else(|e| e.into_inner());
        *guarda = Some(limites);
    }
    crate::definir_nucleos(limites.threads);
    crate::definir_limites_nucleo(
        limites.panorama_largura,
        limites.panorama_vagas,
        limites.estrelas,
    );
    limites
}

/// Detecta, aplica no nucleo e devolve os limites. E o caminho da
/// CLI. Quem usa a biblioteca e ja controla nucleos pelo proprio
/// escalonador, como o EET, nao precisa chamar: gerar continua sem
/// mexer em thread alheia, e o teto do perfil so vale onde ele e
/// aplicado, CLI e mecanismo.
pub fn aplicar_perfil_detectado() -> LimitesHardware {
    definir_limites(LimitesHardware::detectar())
}
