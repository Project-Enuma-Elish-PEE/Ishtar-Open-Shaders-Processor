//! Ishtar Open Shaders-Processor.
//!
//! Mecanismo Rust da ferramenta: recebe pedidos, mantem cache por chave,
//! chama o nucleo Fortran via C ABI e serializa o buffer pronto para
//! transmitir ao client. O calculo de tipo, ceu, iluminacao e agua vive
//! em `fortran/ishtar.f90`, por pedido da Haruna. O Enki gera o mundo e
//! o espalhamento das arvores; a Ishtar so mostra, inclusive desenhando
//! as marcas das arvores que o Enki gerou.

use std::collections::{HashMap, VecDeque};
use std::ffi::{c_float, c_int, c_void};
use std::time::{Duration, Instant};

pub mod hardware;
pub use hardware::{
    analisar_tela, aplicar_perfil_detectado, definir_limites, limites_atuais,
    LimitesHardware, PerfilHardware,
};

/// Teto absoluto de uma textura, independente de perfil: lado e
/// area que cabem no indice de 32 bits do nucleo Fortran e num
/// payload u32 do pacote. O perfil adaptativo aperta bem antes.
pub const MAX_LADO_ABSOLUTO: u32 = 16384;
pub const MAX_PIXELS_ABSOLUTO: u64 = 64 * 1024 * 1024;

/// Bytes RGBA de largura por altura, com conta checada. Em 32 bits
/// a multiplicacao direta estourava usize antes de qualquer erro
/// limpo, e em u32 estourava ainda mais cedo.
pub fn bytes_rgba(largura: u32, altura: u32) -> Result<usize, String> {
    if largura == 0 || altura == 0 {
        return Err("dimensao zero".to_string());
    }
    if largura > MAX_LADO_ABSOLUTO || altura > MAX_LADO_ABSOLUTO {
        return Err(format!(
            "lado acima do teto absoluto {MAX_LADO_ABSOLUTO}: {largura}x{altura}"
        ));
    }
    let pixels = largura as u64 * altura as u64;
    if pixels > MAX_PIXELS_ABSOLUTO {
        return Err(format!(
            "area acima do teto absoluto {MAX_PIXELS_ABSOLUTO} pixels: {largura}x{altura}"
        ));
    }
    usize::try_from(pixels * 4)
        .map_err(|_| "textura nao cabe no espaco de enderecos".to_string())
}

extern "C" {
    fn ishtar_versao() -> c_int;
    fn ishtar_tempo_atm(
        t_c: f64, ur_b: f64, ur_m: f64, ur_a: f64,
        gama_b: f64, gama_m: f64, gama_a: f64, cape: f64,
        subida: f64, inversao: c_int,
        vb_x: f64, vb_z: f64, vm_x: f64, vm_z: f64,
        va_x: f64, va_z: f64, elev_sol: f64, dt: f64,
        reiniciar: c_int, coberturas: *mut f64,
    ) -> c_int;
    fn ishtar_gerar_nuvem(
        tipo: c_int,
        semente: i64,
        largura: c_int,
        altura: c_int,
        tempo: c_float,
        sol_elev: c_float,
        sol_azim: c_float,
        genero: c_int,
        saida: *mut c_void,
    ) -> c_int;
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
#[repr(i32)]
pub enum Tipo {
    Ceu = 1,
    Agua = 2,
    Iluminacao = 3,
    Classificacao = 4,
}

impl Tipo {
    pub fn nome(self) -> &'static str {
        match self {
            Tipo::Ceu => "ceu",
            Tipo::Agua => "agua",
            Tipo::Iluminacao => "iluminacao",
            Tipo::Classificacao => "tipo",
        }
    }
    pub fn de_nome(nome: &str) -> Option<Tipo> {
        match nome {
            "ceu" => Some(Tipo::Ceu),
            "agua" => Some(Tipo::Agua),
            "iluminacao" => Some(Tipo::Iluminacao),
            "tipo" => Some(Tipo::Classificacao),
            _ => None,
        }
    }
}

/// Genero de nuvem do ceu fisico, na ordem da tabela dos especialistas
/// consultados por Mateus. `SemNuvem` e so a atmosfera.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
#[repr(i32)]
pub enum GeneroNuvem {
    SemNuvem = 0,
    Cirrus = 1,
    Cirrocumulus = 2,
    Cirrostratus = 3,
    Altocumulus = 4,
    Altostratus = 5,
    Nimbostratus = 6,
    Stratocumulus = 7,
    Stratus = 8,
    Cumulus = 9,
    Cumulonimbus = 10,
    /// Ceu pelo tempo atmosferico: generos candidatos coexistindo.
    Tempo = 11,
}

impl GeneroNuvem {
    pub fn nome(self) -> &'static str {
        match self {
            GeneroNuvem::SemNuvem => "sem-nuvem",
            GeneroNuvem::Cirrus => "cirrus",
            GeneroNuvem::Cirrocumulus => "cirrocumulus",
            GeneroNuvem::Cirrostratus => "cirrostratus",
            GeneroNuvem::Altocumulus => "altocumulus",
            GeneroNuvem::Altostratus => "altostratus",
            GeneroNuvem::Nimbostratus => "nimbostratus",
            GeneroNuvem::Stratocumulus => "stratocumulus",
            GeneroNuvem::Stratus => "stratus",
            GeneroNuvem::Cumulus => "cumulus",
            GeneroNuvem::Cumulonimbus => "cumulonimbus",
            GeneroNuvem::Tempo => "tempo",
        }
    }
    pub fn de_nome(nome: &str) -> Option<GeneroNuvem> {
        GeneroNuvem::todos().into_iter().find(|g| g.nome() == nome)
    }
    pub fn todos() -> [GeneroNuvem; 12] {
        [
            GeneroNuvem::SemNuvem,
            GeneroNuvem::Cirrus,
            GeneroNuvem::Cirrocumulus,
            GeneroNuvem::Cirrostratus,
            GeneroNuvem::Altocumulus,
            GeneroNuvem::Altostratus,
            GeneroNuvem::Nimbostratus,
            GeneroNuvem::Stratocumulus,
            GeneroNuvem::Stratus,
            GeneroNuvem::Cumulus,
            GeneroNuvem::Cumulonimbus,
            GeneroNuvem::Tempo,
        ]
    }
    /// Os 10 generos da tabela, sem o `SemNuvem`.
    pub fn generos() -> [GeneroNuvem; 10] {
        [
            GeneroNuvem::Cirrus,
            GeneroNuvem::Cirrocumulus,
            GeneroNuvem::Cirrostratus,
            GeneroNuvem::Altocumulus,
            GeneroNuvem::Altostratus,
            GeneroNuvem::Nimbostratus,
            GeneroNuvem::Stratocumulus,
            GeneroNuvem::Stratus,
            GeneroNuvem::Cumulus,
            GeneroNuvem::Cumulonimbus,
        ]
    }
}

/// Tempo atmosferico declarado, decisao de Mateus com amigos
/// especialistas em 2026-12-29: cada genero vira candidato, o
/// tempo decide quanto aparece e o vento para onde vai. O calculo
/// vive no Fortran; aqui so os parametros e os presets.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct TempoAtmosferico {
    pub temp_c: f64,
    /// Umidade relativa baixa, media e alta, 0 a 1.
    pub ur: [f64; 3],
    /// Gradiente termico -dT/dz por camada, K/km.
    pub gama: [f64; 3],
    pub cape: f64,
    /// Subida do ar em m/s, positivo subindo.
    pub subida: f64,
    pub inversao: bool,
    /// Vento por camada baixa, media e alta, m/s em x e z.
    pub vento: [[f64; 2]; 3],
    /// Segundos simulados a avancar neste pedido: cobertura anda
    /// para o alvo e deslocamento acumula o vento da camada.
    pub dt_sim: f64,
    /// Cobertura comeca no alvo e deslocamento zera.
    pub reiniciar: bool,
    /// Segundos simulados ja aplicados ao estado do nucleo por
    /// quem mantem o relogio, somados a cada aplicacao. Entra na
    /// chave do cache em balde de 60 s simulados, declarado: sem
    /// isso o cache devolvia o ceu de antes com a nuvem ja
    /// deslocada pelo vento, e com o dt exato na chave cada
    /// pedido do relogio acelerado era uma entrada nova.
    pub estado_s: f64,
}

impl TempoAtmosferico {
    pub fn preset(nome: &str) -> Option<TempoAtmosferico> {
        let base = TempoAtmosferico {
            temp_c: 25.0, ur: [0.6, 0.5, 0.4], gama: [6.5, 6.5, 6.5],
            cape: 200.0, subida: 0.0, inversao: false,
            vento: [[4.0, 1.0], [8.0, 2.0], [15.0, 3.0]],
            dt_sim: 0.0, reiniciar: true, estado_s: 0.0,
        };
        match nome {
            "convectivo" => Some(TempoAtmosferico {
                temp_c: 30.0, ur: [0.65, 0.55, 0.75],
                gama: [8.5, 7.0, 5.0], cape: 600.0, ..base }),
            "tempestade" => Some(TempoAtmosferico {
                temp_c: 31.0, ur: [0.78, 0.7, 0.8],
                gama: [8.0, 7.5, 6.0], cape: 2200.0, subida: 0.1,
                vento: [[6.0, 2.0], [12.0, 4.0], [22.0, 6.0]], ..base }),
            "frente" => Some(TempoAtmosferico {
                temp_c: 18.0, ur: [0.97, 0.95, 0.85],
                gama: [4.0, 4.0, 4.0], cape: 50.0, subida: 0.05,
                inversao: true,
                vento: [[3.0, 0.0], [6.0, 1.0], [12.0, 2.0]], ..base }),
            "cirrus" => Some(TempoAtmosferico {
                temp_c: 24.0, ur: [0.45, 0.4, 0.88],
                gama: [6.0, 6.0, 5.0], cape: 100.0,
                vento: [[3.0, 0.0], [7.0, 1.0], [25.0, 8.0]], ..base }),
            "limpo" => Some(TempoAtmosferico {
                temp_c: 26.0, ur: [0.4, 0.3, 0.25],
                gama: [6.0, 6.0, 6.0], cape: 50.0, ..base }),
            _ => None,
        }
    }
    pub fn presets() -> [&'static str; 5] {
        ["convectivo", "tempestade", "frente", "cirrus", "limpo"]
    }
    fn chave_bits(&self) -> [u64; 20] {
        [self.temp_c.to_bits(), self.ur[0].to_bits(), self.ur[1].to_bits(),
         self.ur[2].to_bits(), self.gama[0].to_bits(), self.gama[1].to_bits(),
         self.gama[2].to_bits(), self.cape.to_bits(), self.subida.to_bits(),
         self.inversao as u64, self.vento[0][0].to_bits(),
         self.vento[0][1].to_bits(), self.vento[1][0].to_bits(),
         self.vento[1][1].to_bits(), self.vento[2][0].to_bits(),
         self.vento[2][1].to_bits(), self.dt_sim.to_bits(),
         self.reiniciar as u64,
         (self.estado_s / 60.0).round() as i64 as u64, 0]
    }
}

/// Aplica o tempo no nucleo Fortran e devolve a cobertura atual
/// dos 10 generos, na ordem da tabela.
pub fn definir_tempo_atm(tempo: &TempoAtmosferico, elev_sol: f64) -> [f64; 10] {
    let mut coberturas = [0.0f64; 10];
    unsafe {
        ishtar_tempo_atm(
            tempo.temp_c, tempo.ur[0], tempo.ur[1], tempo.ur[2],
            tempo.gama[0], tempo.gama[1], tempo.gama[2], tempo.cape,
            tempo.subida, tempo.inversao as c_int,
            tempo.vento[0][0], tempo.vento[0][1],
            tempo.vento[1][0], tempo.vento[1][1],
            tempo.vento[2][0], tempo.vento[2][1],
            elev_sol, tempo.dt_sim, tempo.reiniciar as c_int,
            coberturas.as_mut_ptr(),
        );
    }
    coberturas
}

extern "C" {
    fn ishtar_astronomia_definir(params: *const f64, n_params: c_int) -> c_int;
    fn ishtar_astronomia_limpar() -> c_int;
    fn ishtar_astronomia_estado(saida: *mut f64, max_saida: c_int) -> c_int;
    fn ishtar_astronomia_cache(acertos: *mut c_int, faltas: *mut c_int) -> c_int;
}

/// Orbita de Kepler configuravel, equacoes da receita dos amigos
/// de Mateus, credito generico: M = 2 pi (t - t0)/P,
/// E - e sen E = M por Newton, r = a (1 - e cos E). `a` em UA
/// para planeta e sois e em km para luas, periodo e t0 em dias,
/// angulos em radianos ao plano equatorial do planeta.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Orbita {
    pub a: f64,
    pub e: f64,
    pub periodo_dias: f64,
    pub t0_dias: f64,
    pub inclinacao_rad: f64,
    pub nodo_rad: f64,
    pub arg_peri_rad: f64,
}

impl Orbita {
    pub const fn parada() -> Orbita {
        Orbita { a: 0.0, e: 0.0, periodo_dias: 365.25, t0_dias: 0.0,
                 inclinacao_rad: 0.0, nodo_rad: 0.0, arg_peri_rad: 0.0 }
    }
    fn vetor(&self, out: &mut Vec<f64>) {
        out.extend([self.a, self.e, self.periodo_dias, self.t0_dias,
                    self.inclinacao_rad, self.nodo_rad, self.arg_peri_rad]);
    }
}

/// Um sol do sistema: orbita em torno do baricentro, luminosidade
/// relativa ao sol de referencia, temperatura para a cor de
/// Planck em 610, 550 e 465 nm e raio para o disco e o eclipse.
/// Par apertado e segundo sol distante sao so parametros: dois
/// sois com a pequeno e fases opostas, ou um segundo com a
/// grande e luminosidade propria.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct SolAstro {
    pub orbita: Orbita,
    pub luminosidade: f64,
    pub temp_k: f64,
    pub raio_km: f64,
}

impl SolAstro {
    pub const fn vazio() -> SolAstro {
        SolAstro { orbita: Orbita::parada(), luminosidade: 0.0,
                   temp_k: 5778.0, raio_km: 696_000.0 }
    }
}

/// Uma lua em orbita do planeta: esfera iluminada por todos os
/// sois, L = albedo/pi soma E max(0, N.s), raio angular
/// asin(R/distancia) e eclipse quando os discos se cobrem.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct LuaAstro {
    pub orbita: Orbita,
    pub raio_km: f64,
    pub albedo: f64,
}

impl LuaAstro {
    pub const fn vazia() -> LuaAstro {
        LuaAstro { orbita: Orbita::parada(), raio_km: 1737.0, albedo: 0.28 }
    }
}

/// Astronomia do ceu, receita dos amigos de Mateus com credito
/// generico. Com astronomia no pedido, a efemeride de Kepler
/// manda no ceu: posicao dos sois e das luas, rotacao do planeta
/// 2 pi t/Tdia com inclinacao de eixo e latitude, soma por sol
/// na atmosfera e na nuvem, estrelas de magnitude e cor de
/// Planck, galaxia e nebulosa integradas em panorama inercial
/// em cache e composicao L = Lceu + Tatm Tnuvem Lastros atras
/// da atmosfera e da nuvem. De dia o fundo some por exposicao.
/// Exagero artistico declarado: escala dos discos, fluxo das
/// estrelas e ganhos de galaxia e nebulosa. Sem astronomia, o
/// ceu e o de antes, um sol pela elevacao e azimute do pedido.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Astronomia {
    /// Tempo em dias desde a epoca das orbitas.
    pub t_dias: f64,
    pub latitude_rad: f64,
    /// Inclinacao do eixo, entra na inclinacao da orbita do
    /// planeta ao plano equatorial dos presets.
    pub inclinacao_eixo_rad: f64,
    pub dia_horas: f64,
    pub fase_rotacao_rad: f64,
    pub orbita_planeta: Orbita,
    pub sois: [SolAstro; 4],
    pub n_sois: usize,
    pub luas: [LuaAstro; 4],
    pub n_luas: usize,
    /// Estrelas uniformes na esfera, receita com 9000.
    pub n_estrelas: u32,
    pub ganho_estrelas: f64,
    pub ganho_galaxia: f64,
    pub ganho_nebulosa: f64,
    /// Ampliacao artistica declarada dos discos no panorama.
    pub escala_disco_sol: f64,
    pub escala_disco_lua: f64,
    /// Editor de ceu: ganho do luar na soma do ar e da nuvem.
    pub ganho_luar: f64,
    /// Multiplicador manual do k de exposicao automatica.
    pub exposicao: f64,
    /// Forca da cor artistica depois da fisica, 0 a 1.
    pub cor_forte: f64,
}

impl Astronomia {
    fn base() -> Astronomia {
        let incl = 0.409;
        Astronomia {
            t_dias: 80.0,
            latitude_rad: -0.349,
            inclinacao_eixo_rad: incl,
            dia_horas: 24.0,
            fase_rotacao_rad: 0.0,
            orbita_planeta: Orbita {
                a: 1.0, e: 0.0167, periodo_dias: 365.25, t0_dias: 3.0,
                inclinacao_rad: incl, nodo_rad: 0.0, arg_peri_rad: 0.0,
            },
            sois: [
                SolAstro { orbita: Orbita::parada(), luminosidade: 1.0,
                           temp_k: 5778.0, raio_km: 696_000.0 },
                SolAstro::vazio(), SolAstro::vazio(), SolAstro::vazio(),
            ],
            n_sois: 1,
            luas: [
                LuaAstro {
                    orbita: Orbita {
                        a: 384_400.0, e: 0.055, periodo_dias: 27.32,
                        t0_dias: 0.0, inclinacao_rad: 0.089,
                        nodo_rad: 0.5, arg_peri_rad: 0.0,
                    },
                    raio_km: 1737.0, albedo: 0.20,
                },
                LuaAstro::vazia(), LuaAstro::vazia(), LuaAstro::vazia(),
            ],
            n_luas: 1,
            n_estrelas: 9000,
            ganho_estrelas: 1.0,
            ganho_galaxia: 0.075,
            ganho_nebulosa: 0.55,
            escala_disco_sol: 4.0,
            escala_disco_lua: 6.0,
            ganho_luar: 1.0,
            exposicao: 1.0,
            cor_forte: 1.0,
        }
    }

    pub fn preset(nome: &str) -> Option<Astronomia> {
        let base = Astronomia::base();
        match nome {
            "noite-limpa" => Some(Astronomia {
                t_dias: 94.0, fase_rotacao_rad: 2.4,
                ganho_estrelas: 0.85, ..base }),
            "dois-sois" => {
                let incl = base.inclinacao_eixo_rad;
                let par = |t0: f64| Orbita {
                    a: 0.18, e: 0.1, periodo_dias: 56.0, t0_dias: t0,
                    inclinacao_rad: incl, nodo_rad: 0.0, arg_peri_rad: 0.0,
                };
                Some(Astronomia {
                    t_dias: 74.0, fase_rotacao_rad: 3.0,
                    orbita_planeta: Orbita {
                        a: 1.35, e: 0.02, periodo_dias: 405.0,
                        t0_dias: 3.0, inclinacao_rad: incl,
                        nodo_rad: 0.0, arg_peri_rad: 0.0,
                    },
                    sois: [
                        SolAstro { orbita: par(0.0), luminosidade: 1.0,
                                   temp_k: 5778.0, raio_km: 696_000.0 },
                        SolAstro { orbita: par(28.0), luminosidade: 0.55,
                                   temp_k: 4800.0, raio_km: 500_000.0 },
                        SolAstro::vazio(), SolAstro::vazio(),
                    ],
                    n_sois: 2,
                    ganho_galaxia: 0.04,
                    ganho_nebulosa: 0.35,
                    ..base
                })
            }
            "lua-cheia" => {
                let mut a = Astronomia { t_dias: 85.0,
                    fase_rotacao_rad: 0.4,
                    ganho_galaxia: 0.09, ganho_nebulosa: 0.75, ..base };
                a.luas[0].albedo = 0.30;
                Some(a)
            }
            "galaxia" => Some(Astronomia {
                fase_rotacao_rad: 0.7, n_luas: 0,
                ganho_estrelas: 1.05, ganho_galaxia: 0.18,
                ganho_nebulosa: 1.6, ..base }),
            "por-do-sol-lua" => Some(Astronomia {
                t_dias: 88.0, fase_rotacao_rad: 2.93,
                ganho_galaxia: 0.05, ..base }),
            _ => None,
        }
    }

    /// Editor de ceu: troca a quantidade de sois e luas, 1 a 4
    /// sois e 0 a 4 luas, preenchendo os novos com orbitas
    /// variadas declaradas e mantendo os que ja existiam.
    pub fn com_quantidades(mut self, n_sois: usize, n_luas: usize) -> Astronomia {
        let incl = self.inclinacao_eixo_rad;
        self.n_sois = n_sois.clamp(1, 4);
        self.n_luas = n_luas.min(4);
        for i in 0..self.n_sois {
            if self.sois[i].luminosidade <= 0.0 {
                let f = i as f64;
                self.sois[i] = SolAstro {
                    orbita: Orbita {
                        a: 0.18 + 0.22 * f, e: 0.08, periodo_dias: 56.0 + 90.0 * f,
                        t0_dias: 28.0 * f, inclinacao_rad: incl,
                        nodo_rad: 0.4 * f, arg_peri_rad: 0.0,
                    },
                    luminosidade: 0.55 / (1.0 + 0.4 * f),
                    temp_k: 4800.0 - 500.0 * f,
                    raio_km: 500_000.0,
                };
            }
        }
        for i in 0..self.n_luas {
            if self.luas[i].orbita.a <= 0.0 {
                let f = i as f64;
                self.luas[i] = LuaAstro {
                    orbita: Orbita {
                        a: 384_400.0 * (1.0 + 0.55 * f), e: 0.05,
                        periodo_dias: 27.32 * (1.0 + 0.8 * f),
                        t0_dias: 9.0 * f, inclinacao_rad: 0.089 + 0.05 * f,
                        nodo_rad: 0.5 + 0.7 * f, arg_peri_rad: 0.0,
                    },
                    raio_km: 1737.0 / (1.0 + 0.3 * f),
                    albedo: 0.20,
                };
            }
        }
        self
    }

    /// Limites validados do editor de ceu, aplicados em toda
    /// entrada de interface e CLI.
    pub fn validar_editor(&mut self) {
        self.n_sois = self.n_sois.clamp(1, 4);
        self.n_luas = self.n_luas.min(4);
        self.n_estrelas = self.n_estrelas.min(60_000);
        self.ganho_estrelas = self.ganho_estrelas.clamp(0.0, 4.0);
        self.ganho_galaxia = self.ganho_galaxia.clamp(0.0, 1.0);
        self.ganho_nebulosa = self.ganho_nebulosa.clamp(0.0, 4.0);
        self.ganho_luar = self.ganho_luar.clamp(0.0, 8.0);
        self.exposicao = self.exposicao.clamp(0.05, 20.0);
        self.cor_forte = self.cor_forte.clamp(0.0, 1.0);
        self.escala_disco_sol = self.escala_disco_sol.clamp(0.5, 12.0);
        self.escala_disco_lua = self.escala_disco_lua.clamp(0.5, 16.0);
    }

    pub fn presets() -> [&'static str; 5] {
        ["noite-limpa", "dois-sois", "lua-cheia", "galaxia",
         "por-do-sol-lua"]
    }

    /// Vetor achatado da ABI, layout versao 1: t, latitude,
    /// inclinacao, dia, fase, orbita do planeta em 7, n_sois,
    /// n_luas, n_estrelas, ganhos de estrelas, galaxia e
    /// nebulosa, escalas de disco de sol e lua, depois 10 por
    /// sol (orbita em 7, luminosidade, temperatura, raio) e 9
    /// por lua (orbita em 7, raio, albedo).
    fn vetor_abi(&self) -> Vec<f64> {
        let mut v = vec![
            self.t_dias, self.latitude_rad, self.inclinacao_eixo_rad,
            self.dia_horas, self.fase_rotacao_rad,
        ];
        self.orbita_planeta.vetor(&mut v);
        v.extend([
            self.n_sois as f64, self.n_luas as f64,
            self.n_estrelas as f64, self.ganho_estrelas,
            self.ganho_galaxia, self.ganho_nebulosa,
            self.escala_disco_sol, self.escala_disco_lua,
        ]);
        for sol in &self.sois[..self.n_sois.min(4)] {
            sol.orbita.vetor(&mut v);
            v.extend([sol.luminosidade, sol.temp_k, sol.raio_km]);
        }
        for lua in &self.luas[..self.n_luas.min(4)] {
            lua.orbita.vetor(&mut v);
            v.extend([lua.raio_km, lua.albedo]);
        }
        // Editor de ceu no fim do vetor: luar, exposicao, cor forte.
        v.extend([self.ganho_luar, self.exposicao, self.cor_forte]);
        v
    }

    fn chave_bits(&self) -> [u64; 104] {
        let mut bits = [0u64; 104];
        // Tempo quantizado na chave, declarado: t em balde de
        // 1 min simulado e fase de rotacao em 1/1440 de volta.
        // Relogio acelerado muda t a cada pedido; sem balde o
        // cache nunca acertava e crescia sem teto, e 1 min de
        // ceu nao muda pixel de forma visivel.
        let t_q = (self.t_dias * 1440.0).round() / 1440.0;
        let fase_q = (self.fase_rotacao_rad / std::f64::consts::TAU * 1440.0)
            .round() / 1440.0 * std::f64::consts::TAU;
        let mut valores = vec![
            t_q, self.latitude_rad, self.inclinacao_eixo_rad,
            self.dia_horas, fase_q,
        ];
        self.orbita_planeta.vetor(&mut valores);
        valores.extend([
            self.n_sois as f64, self.n_luas as f64,
            self.n_estrelas as f64, self.ganho_estrelas,
            self.ganho_galaxia, self.ganho_nebulosa,
            self.escala_disco_sol, self.escala_disco_lua,
        ]);
        for sol in &self.sois {
            sol.orbita.vetor(&mut valores);
            valores.extend([sol.luminosidade, sol.temp_k, sol.raio_km]);
        }
        for lua in &self.luas {
            lua.orbita.vetor(&mut valores);
            valores.extend([lua.raio_km, lua.albedo]);
        }
        valores.extend([self.ganho_luar, self.exposicao, self.cor_forte]);
        for (i, valor) in valores.iter().enumerate() {
            bits[i] = valor.to_bits();
        }
        bits
    }
}

/// Estado de um sol no ceu local, para o EET iluminar e sombrear
/// com a mesma efemeride que desenha o panorama. Direcao no
/// panorama: x leste, y cima, z sul. Intensidade ja desconta o
/// eclipse, na escala E_SOL da atmosfera com L igual a 1 a 1 UA.
#[derive(Clone, Copy, Debug)]
pub struct SolEstado {
    pub direcao: [f64; 3],
    pub elevacao_rad: f64,
    pub azimute_rad: f64,
    pub distancia_ua: f64,
    pub intensidade: f64,
    pub raio_angular_rad: f64,
    pub cor: [f64; 3],
    /// Fracao do disco coberta por luas, 0 a 1.
    pub eclipse: f64,
}

/// Estado de uma lua no ceu local.
#[derive(Clone, Copy, Debug)]
pub struct LuaEstado {
    pub direcao: [f64; 3],
    pub elevacao_rad: f64,
    pub azimute_rad: f64,
    pub distancia_km: f64,
    pub raio_angular_rad: f64,
    /// Fracao iluminada vista do planeta, 0 nova e 1 cheia.
    pub fase: f64,
    pub albedo: f64,
    /// Sombra do planeta na lua, 0 fora e 1 na umbra.
    pub sombra_planeta: f64,
}

#[derive(Clone, Debug)]
pub struct EstadoAstronomia {
    pub sois: Vec<SolEstado>,
    pub luas: Vec<LuaEstado>,
    /// Exposicao do fundo de estrelas, galaxia e nebulosa: perto
    /// de 0 de dia e 1 a noite.
    pub exposicao_fundo: f64,
    pub rotacao_rad: f64,
}

/// Aplica a astronomia no nucleo Fortran e devolve o estado dos
/// corpos. O estado fica no nucleo para o proximo gerar de ceu,
/// como o tempo atmosferico: quem gera sem astronomia limpa.
pub fn definir_astronomia(astro: &Astronomia) -> Result<EstadoAstronomia, String> {
    if astro.n_sois == 0 || astro.n_sois > 4 || astro.n_luas > 4 {
        return Err("astronomia precisa de 1 a 4 sois e 0 a 4 luas".to_string());
    }
    let vetor = astro.vetor_abi();
    let status = unsafe {
        ishtar_astronomia_definir(vetor.as_ptr(), vetor.len() as c_int)
    };
    if status != 0 {
        return Err(format!(
            "nucleo Fortran recusou a astronomia, status {status}"));
    }
    let mut bruto = vec![0.0f64; 4 + 4 * 12 + 4 * 12];
    let conta = unsafe {
        ishtar_astronomia_estado(bruto.as_mut_ptr(), bruto.len() as c_int)
    };
    if conta < 4 {
        return Err("nucleo Fortran nao devolveu o estado da astronomia".to_string());
    }
    let n_sois = bruto[0] as usize;
    let n_luas = bruto[1] as usize;
    let mut sois = Vec::new();
    for i in 0..n_sois {
        let b = &bruto[4 + i * 12..4 + i * 12 + 12];
        sois.push(SolEstado {
            direcao: [b[0], b[1], b[2]],
            elevacao_rad: b[3],
            azimute_rad: b[4],
            distancia_ua: b[5],
            intensidade: b[6],
            raio_angular_rad: b[7],
            cor: [b[8], b[9], b[10]],
            eclipse: b[11],
        });
    }
    let mut luas = Vec::new();
    for i in 0..n_luas {
        let base = 4 + n_sois * 12 + i * 12;
        let b = &bruto[base..base + 12];
        luas.push(LuaEstado {
            direcao: [b[0], b[1], b[2]],
            elevacao_rad: b[3],
            azimute_rad: b[4],
            distancia_km: b[5],
            raio_angular_rad: b[6],
            fase: b[7],
            albedo: b[8],
            sombra_planeta: b[9],
        });
    }
    Ok(EstadoAstronomia {
        sois,
        luas,
        exposicao_fundo: bruto[2],
        rotacao_rad: bruto[3],
    })
}

pub fn limpar_astronomia() {
    unsafe { ishtar_astronomia_limpar() };
}

extern "C" {
    fn ishtar_definir_visibilidade_sois(vk: *const f64) -> c_int;
}

/// Vk do observador por sol, fracao do disco visivel atras do
/// terreno e das copas na celula da camera, receita dos amigos
/// em 2026-12-29. Entra no raio crepuscular da atmosfera e da
/// nuvem de cada sol, para o segundo sol nao iluminar atraves
/// do morro no feixe. Sem chamar, vale 1 para todos.
pub fn definir_visibilidade_sois(vk: &[f64]) {
    let mut vetor = [1.0f64; 4];
    for (i, v) in vk.iter().take(4).enumerate() {
        vetor[i] = v.clamp(0.0, 1.0);
    }
    unsafe { ishtar_definir_visibilidade_sois(vetor.as_ptr()) };
}

/// Fracao do disco solar acima do horizonte, raio angular de
/// 0,27 grau: sol com elevacao maior que -0,27 grau entra na
/// soma com disco parcial, acima de +0,27 vale 1 exato. Mesma
/// rampa suave do nucleo Fortran, para quem chama decidir quais
/// sois precisam de mapa de sombra.
pub fn fracao_disco_sol(elevacao_rad: f64) -> f64 {
    let raio = 0.27f64.to_radians();
    let t = ((elevacao_rad + raio) / (2.0 * raio)).clamp(0.0, 1.0);
    t * t * (3.0 - 2.0 * t)
}

/// Um sol para iluminar campos somando contribuicoes: direcao,
/// intensidade relativa ao sol de referencia, ja com Tatm e
/// Tnuvem dobrados por quem chama, e cor RGB normalizada.
#[derive(Clone, Copy, Debug)]
pub struct SolIluminacao {
    pub elevacao_rad: f32,
    pub azimute_rad: f32,
    pub intensidade_relativa: f32,
    pub cor: [f32; 3],
}

/// Acertos e faltas do cache do panorama inercial do fundo de
/// estrelas, galaxia e nebulosa no nucleo.
pub fn cache_panorama_astros() -> (u64, u64) {
    let (mut acertos, mut faltas) = (0 as c_int, 0 as c_int);
    unsafe { ishtar_astronomia_cache(&mut acertos, &mut faltas) };
    (acertos.max(0) as u64, faltas.max(0) as u64)
}

#[derive(Clone, Copy, Debug)]
pub struct Pedido {
    pub tipo: Tipo,
    pub semente: i64,
    pub largura: u32,
    pub altura: u32,
    pub tempo: f32,
    pub sol_elev: f32,
    pub sol_azim: f32,
    pub genero_nuvem: GeneroNuvem,
    /// Tempo atmosferico, so usado com genero Tempo.
    pub tempo_atm: Option<TempoAtmosferico>,
    /// Astronomia do ceu: com ela, a efemeride posiciona sois e
    /// luas e sol_elev e sol_azim nao mandam mais no ceu.
    pub astronomia: Option<Astronomia>,
    /// Vk do observador por sol para o raio crepuscular, fracao
    /// do disco visivel atras do terreno e das copas. Padrao 1.
    /// Entra na chave do cache quantizado em 0,05.
    pub vis_feixe: [f64; 4],
}

impl Pedido {
    pub fn novo(tipo: Tipo, semente: i64, largura: u32, altura: u32) -> Self {
        Pedido {
            tipo,
            semente,
            largura,
            altura,
            tempo: 0.0,
            sol_elev: 0.9,
            sol_azim: 0.7,
            genero_nuvem: GeneroNuvem::Cumulus,
            tempo_atm: None,
            astronomia: None,
            vis_feixe: [1.0; 4],
        }
    }
    fn chave(&self) -> Chave {
        // Sol em balde de 0,25 grau e tempo de animacao em balde
        // de 0,05 s, declarados, mesma receita do cache de sombra
        // do EET: relogio andando devagar acerta o cache em vez
        // de gerar textura nova a cada pedido, e o pixel dentro
        // do balde e o mesmo para o olho.
        let balde_sol = 0.25f32.to_radians();
        Chave {
            tipo: self.tipo,
            semente: self.semente,
            largura: self.largura,
            altura: self.altura,
            tempo: ((self.tempo / 0.05).round() as i64) as u32,
            sol_elev: ((self.sol_elev / balde_sol).round() as i64) as u32,
            sol_azim: ((self.sol_azim / balde_sol).round() as i64) as u32,
            genero_nuvem: self.genero_nuvem,
            tempo_atm: self.tempo_atm.map(|t| t.chave_bits()),
            astronomia: self.astronomia.map(|a| a.chave_bits()),
            vis_feixe: self.vis_feixe.map(|v| (v.clamp(0.0, 1.0) * 20.0).round() as i64),
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
struct Chave {
    tipo: Tipo,
    semente: i64,
    largura: u32,
    altura: u32,
    tempo: u32,
    sol_elev: u32,
    sol_azim: u32,
    genero_nuvem: GeneroNuvem,
    tempo_atm: Option<[u64; 20]>,
    astronomia: Option<[u64; 104]>,
    vis_feixe: [i64; 4],
}

#[derive(Clone, Debug)]
pub struct Textura {
    pub pedido: Pedido,
    /// RGBA8, linha a linha, origem no canto superior esquerdo.
    pub rgba: Vec<u8>,
    pub tempo_geracao: Duration,
}

impl Textura {
    /// Serializa para transmitir: cabecalho little-endian no espirito do
    /// protocolo v1 do Temenanki, depois o payload RGBA cru.
    /// Formato v3: "ISHT" | versao u16 | tipo u8 | comprimido u8 |
    /// largura u32 | altura u32 | semente i64 | tempo f32 | sol_elev f32 |
    /// sol_azim f32 | tamanho_payload u32 | fnv1a64 u64 |
    /// genero_nuvem i32 | payload. Cabecalho de 52 bytes.
    /// Serializa conferindo o tamanho do payload. O cabecalho e
    /// little-endian explicito byte a byte, entao o pacote e o
    /// mesmo em x86, SPARC big-endian e qualquer outra CPU. O
    /// payload RGBA e ordem de bytes, sem palavra para inverter.
    pub fn serializar_conferido(&self) -> Result<Vec<u8>, String> {
        if self.rgba.len() > u32::MAX as usize {
            return Err("payload acima do u32 do cabecalho do pacote".to_string());
        }
        Ok(self.serializar())
    }

    pub fn serializar(&self) -> Vec<u8> {
        assert!(
            self.rgba.len() <= u32::MAX as usize,
            "payload acima do u32 do cabecalho do pacote, use serializar_conferido"
        );
        let mut out = Vec::with_capacity(52 + self.rgba.len());
        out.extend_from_slice(b"ISHT");
        out.extend_from_slice(&3u16.to_le_bytes());
        out.push(self.pedido.tipo as u8);
        out.push(0);
        out.extend_from_slice(&self.pedido.largura.to_le_bytes());
        out.extend_from_slice(&self.pedido.altura.to_le_bytes());
        out.extend_from_slice(&self.pedido.semente.to_le_bytes());
        out.extend_from_slice(&self.pedido.tempo.to_le_bytes());
        out.extend_from_slice(&self.pedido.sol_elev.to_le_bytes());
        out.extend_from_slice(&self.pedido.sol_azim.to_le_bytes());
        out.extend_from_slice(&(self.rgba.len() as u32).to_le_bytes());
        out.extend_from_slice(&fnv1a64(&self.rgba).to_le_bytes());
        out.extend_from_slice(&(self.pedido.genero_nuvem as i32).to_le_bytes());
        out.extend_from_slice(&self.rgba);
        out
    }
}

pub fn fnv1a64(dados: &[u8]) -> u64 {
    let mut h: u64 = 0xcbf29ce484222325;
    for &b in dados {
        h ^= b as u64;
        h = h.wrapping_mul(0x100000001b3);
    }
    h
}

pub fn versao_nucleo() -> i32 {
    unsafe { ishtar_versao() }
}

/// Gera conferindo antes o teto do perfil de hardware. E o
/// caminho da CLI e do mecanismo. O `gerar` direto so confere o
/// teto absoluto, para quem chama a biblioteca com o proprio
/// orcamento nao ser surpreendido por deteccao de maquina.
pub fn gerar_com_limites(pedido: Pedido, limites: &LimitesHardware) -> Result<Textura, String> {
    limites.validar_dimensoes(pedido.largura, pedido.altura)?;
    gerar(pedido)
}

pub fn gerar(pedido: Pedido) -> Result<Textura, String> {
    let total_rgba = bytes_rgba(pedido.largura, pedido.altura)?;
    let elev_tempo = match &pedido.astronomia {
        Some(astro) => definir_astronomia(astro)?
            .sois.first().map(|s| s.elevacao_rad)
            .unwrap_or(pedido.sol_elev as f64),
        None => {
            limpar_astronomia();
            pedido.sol_elev as f64
        }
    };
    definir_visibilidade_sois(&pedido.vis_feixe);
    if pedido.genero_nuvem == GeneroNuvem::Tempo {
        if let Some(tempo) = &pedido.tempo_atm {
            definir_tempo_atm(tempo, elev_tempo);
        }
    }
    let inicio = Instant::now();
    let mut rgba = vec![0u8; total_rgba];
    let status = unsafe {
        ishtar_gerar_nuvem(
            pedido.tipo as c_int,
            pedido.semente,
            pedido.largura as c_int,
            pedido.altura as c_int,
            pedido.tempo,
            pedido.sol_elev,
            pedido.sol_azim,
            pedido.genero_nuvem as c_int,
            rgba.as_mut_ptr() as *mut c_void,
        )
    };
    match status {
        0 => Ok(Textura {
            pedido,
            rgba,
            tempo_geracao: inicio.elapsed(),
        }),
        1 => Err("nucleo Fortran recusou a dimensao".to_string()),
        2 => Err("nucleo Fortran nao conhece o tipo".to_string()),
        3 => Err("nucleo Fortran nao conhece o genero de nuvem".to_string()),
        99 => Err(
            "build sem Fortran (ISHTAR_SEM_FORTRAN=1): diagnostico e perfil \
             funcionam, geracao nao. Compile com um compilador Fortran"
                .to_string(),
        ),
        outro => Err(format!("nucleo Fortran retornou status {outro}")),
    }
}

/// Mecanismo com fila simples e cache por chave completa do pedido.
/// No Temenanki-Server futuro, a fila vira o ponto onde os pedidos dos
/// clients entram e o cache evita recalcular textura ja transmitida.
///
/// O cache tem teto em itens e em bytes pelo perfil de hardware:
/// 128 texturas de 4096x4096 seriam 8 GiB, teto em itens sozinho
/// nao protege maquina nenhuma. Despejo do menos usado recente,
/// textura maior que o teto em bytes nao entra no cache.
pub struct Mecanismo {
    fila: VecDeque<Pedido>,
    cache: HashMap<Chave, Textura>,
    ordem: VecDeque<Chave>,
    bytes_cache: u64,
    limites: LimitesHardware,
    pub acertos: u64,
    pub faltas: u64,
}

impl Default for Mecanismo {
    fn default() -> Self {
        Self::novo()
    }
}

impl Mecanismo {
    /// Mecanismo com os limites vigentes do processo, detectados
    /// ou definidos pela CLI com --perfil.
    pub fn novo() -> Self {
        Self::com_limites(limites_atuais())
    }

    pub fn com_perfil(perfil: PerfilHardware) -> Self {
        let atuais = limites_atuais();
        Self::com_limites(LimitesHardware::do_perfil(
            perfil,
            atuais.nucleos_detectados,
            atuais.memoria_bytes,
        ))
    }

    pub fn com_limites(limites: LimitesHardware) -> Self {
        Mecanismo {
            fila: VecDeque::new(),
            cache: HashMap::new(),
            ordem: VecDeque::new(),
            bytes_cache: 0,
            limites,
            acertos: 0,
            faltas: 0,
        }
    }

    pub fn limites(&self) -> LimitesHardware {
        self.limites
    }

    pub fn enfileirar(&mut self, pedido: Pedido) {
        self.fila.push_back(pedido);
    }

    pub fn pendentes(&self) -> usize {
        self.fila.len()
    }

    /// Processa o proximo pedido da fila. Retorna a textura e se veio do cache.
    pub fn processar_proximo(&mut self) -> Option<Result<(Textura, bool), String>> {
        let pedido = self.fila.pop_front()?;
        Some(self.atender(pedido))
    }

    pub fn atender(&mut self, pedido: Pedido) -> Result<(Textura, bool), String> {
        self.limites.validar_dimensoes(pedido.largura, pedido.altura)?;
        let chave = pedido.chave();
        if let Some(textura) = self.cache.get(&chave) {
            self.acertos += 1;
            let textura = textura.clone();
            self.tocar(&chave);
            return Ok((textura, true));
        }
        self.faltas += 1;
        let textura = gerar(pedido)?;
        let bytes = textura.rgba.len() as u64;
        if self.limites.cache_itens > 0 && bytes <= self.limites.cache_bytes {
            while self.cache.len() >= self.limites.cache_itens
                || self.bytes_cache + bytes > self.limites.cache_bytes
            {
                if !self.despejar_mais_antiga() {
                    break;
                }
            }
            if self.cache.len() < self.limites.cache_itens
                && self.bytes_cache + bytes <= self.limites.cache_bytes
            {
                self.bytes_cache += bytes;
                self.ordem.push_back(chave);
                self.cache.insert(chave, textura.clone());
            }
        }
        Ok((textura, false))
    }

    fn tocar(&mut self, chave: &Chave) {
        if let Some(pos) = self.ordem.iter().position(|c| c == chave) {
            if let Some(c) = self.ordem.remove(pos) {
                self.ordem.push_back(c);
            }
        }
    }

    fn despejar_mais_antiga(&mut self) -> bool {
        while let Some(chave) = self.ordem.pop_front() {
            if let Some(textura) = self.cache.remove(&chave) {
                self.bytes_cache = self.bytes_cache.saturating_sub(textura.rgba.len() as u64);
                return true;
            }
        }
        false
    }

    pub fn itens_cache(&self) -> usize {
        self.cache.len()
    }

    pub fn bytes_cache(&self) -> u64 {
        self.bytes_cache
    }
}

/// PNG minimo sem dependencias: blocos stored no zlib, filtro zero.
/// Serve para amostra e preview; o caminho de transmissao usa serializar().
///
/// Escrita em fluxo, linha a linha, com um bloco de 64 KiB de
/// trabalho: a versao anterior montava o bruto, o zlib e o PNG
/// inteiros em memoria, tres copias da textura, o que num perfil
/// minimo e memoria jogada fora. Cabecalhos PNG sao big-endian
/// explicitos com to_be_bytes, iguais em x86 e SPARC.
pub fn escrever_png(textura: &Textura, caminho: &std::path::Path) -> std::io::Result<()> {
    use std::io::Write;
    let (w, h) = (textura.pedido.largura, textura.pedido.altura);
    let esperado = bytes_rgba(w, h).map_err(|e| {
        std::io::Error::new(std::io::ErrorKind::InvalidInput, e)
    })?;
    if textura.rgba.len() != esperado {
        return Err(std::io::Error::new(
            std::io::ErrorKind::InvalidInput,
            "buffer RGBA nao confere com largura e altura do pedido",
        ));
    }
    let arquivo = std::fs::File::create(caminho)?;
    let mut saida = std::io::BufWriter::with_capacity(8192, arquivo);
    saida.write_all(b"\x89PNG\r\n\x1a\n")?;
    let mut ihdr = Vec::with_capacity(13);
    ihdr.extend_from_slice(&w.to_be_bytes());
    ihdr.extend_from_slice(&h.to_be_bytes());
    ihdr.extend_from_slice(&[8, 6, 0, 0, 0]);
    escrever_bloco_png(&mut saida, b"IHDR", &ihdr)?;

    // Fluxo zlib de blocos stored: cabecalho 0x78 0x01 no primeiro
    // IDAT, um bloco de ate 65535 bytes crus por IDAT e Adler32
    // big-endian no fim do ultimo.
    let linha = w as usize * 4;
    let mut bloco: Vec<u8> = Vec::with_capacity(65535);
    let mut primeiro = true;
    let (mut adler_a, mut adler_b) = (1u32, 0u32);
    let despejar = |saida: &mut std::io::BufWriter<std::fs::File>,
                        bloco: &[u8],
                        ultimo: bool,
                        primeiro: bool,
                        adler: u32|
     -> std::io::Result<()> {
        let mut dados = Vec::with_capacity(bloco.len() + 11);
        if primeiro {
            dados.extend_from_slice(&[0x78, 0x01]);
        }
        dados.push(if ultimo { 1 } else { 0 });
        dados.extend_from_slice(&(bloco.len() as u16).to_le_bytes());
        dados.extend_from_slice(&(!(bloco.len() as u16)).to_le_bytes());
        dados.extend_from_slice(bloco);
        if ultimo {
            dados.extend_from_slice(&adler.to_be_bytes());
        }
        escrever_bloco_png(saida, b"IDAT", &dados)
    };
    for y in 0..h as usize {
        let filtro = [0u8];
        let row = &textura.rgba[y * linha..(y + 1) * linha];
        for pedaco in [&filtro[..], row] {
            for &byte in pedaco {
                adler_a = (adler_a + byte as u32) % 65521;
                adler_b = (adler_b + adler_a) % 65521;
            }
            let mut resto = pedaco;
            while !resto.is_empty() {
                let cabe = (65535 - bloco.len()).min(resto.len());
                bloco.extend_from_slice(&resto[..cabe]);
                resto = &resto[cabe..];
                let mais = !resto.is_empty() || y + 1 < h as usize;
                if bloco.len() == 65535 && mais {
                    despejar(&mut saida, &bloco, false, primeiro, 0)?;
                    primeiro = false;
                    bloco.clear();
                }
            }
        }
    }
    let adler = (adler_b << 16) | adler_a;
    despejar(&mut saida, &bloco, true, primeiro, adler)?;
    escrever_bloco_png(&mut saida, b"IEND", &[])?;
    saida.flush()
}

fn escrever_bloco_png(
    saida: &mut impl std::io::Write,
    nome: &[u8; 4],
    dados: &[u8],
) -> std::io::Result<()> {
    saida.write_all(&(dados.len() as u32).to_be_bytes())?;
    saida.write_all(nome)?;
    saida.write_all(dados)?;
    let mut crc = crc32_atualizar(0xFFFF_FFFF, nome);
    crc = crc32_atualizar(crc, dados);
    saida.write_all(&(!crc).to_be_bytes())
}

fn crc32_atualizar(mut crc: u32, dados: &[u8]) -> u32 {
    for &b in dados {
        crc ^= b as u32;
        for _ in 0..8 {
            crc = if crc & 1 != 0 {
                (crc >> 1) ^ 0xEDB8_8320
            } else {
                crc >> 1
            };
        }
    }
    crc
}

/// Campos do mundo do Enki que a Ishtar pode usar, no contrato lido
/// em Enki-Open-WorldGenerator `src/terrain/mod.rs`, struct `World`:
/// grade `n` por `n`, `world` e `sea` em metros, `height` em metros,
/// `river`, `temp` e `humid` em 0..1, `mask` 1 dentro da forma e 0
/// fora. Indice `j * n + i`. O campo `water` do Enki nao entra aqui:
/// agua apresentada e so da Ishtar, e `water` e gabarito de teste de
/// quem chama. Os campos entram emprestados, sem copiar o `World`.
pub struct CamposEnki<'a> {
    pub n: usize,
    pub mundo_m: f64,
    pub mar_m: f64,
    pub height: &'a [f32],
    pub river: &'a [f32],
    pub temp: &'a [f32],
    pub humid: &'a [f32],
    pub mask: &'a [u8],
}

extern "C" {
    fn ishtar_gerar_campos_sois(
        n: c_int,
        mundo_m: f64,
        mar_m: f64,
        height: *const c_void,
        river: *const c_void,
        temp: *const c_void,
        humid: *const c_void,
        mask: *const c_void,
        n_sois: c_int,
        elevs: *const c_float,
        azims: *const c_float,
        intensidades: *const c_float,
        cores: *const c_float,
        visibilidades: *const c_float,
        saida: *mut c_void,
    ) -> c_int;
    fn ishtar_gerar_campos(
        n: c_int,
        mundo_m: f64,
        mar_m: f64,
        height: *const c_void,
        river: *const c_void,
        temp: *const c_void,
        humid: *const c_void,
        mask: *const c_void,
        iluminar: c_int,
        sol_elev: c_float,
        sol_azim: c_float,
        saida: *mut c_void,
    ) -> c_int;
}

/// Superficie de agua decidida pela Ishtar, celula a celula na grade
/// do mundo: `nivel` em metros, igual a `height` onde seco, e
/// `profundidade` maior que zero onde ha agua da Ishtar.
pub struct SuperficieAgua {
    pub nivel: Vec<f32>,
    pub profundidade: Vec<f32>,
}

impl SuperficieAgua {
    pub fn celulas_com_agua(&self) -> usize {
        self.profundidade.iter().filter(|&&d| d > 0.05).count()
    }
}

extern "C" {
    fn ishtar_superficie_agua(
        n: c_int,
        mundo_m: f64,
        mar_m: f64,
        height: *const c_void,
        river: *const c_void,
        mask: *const c_void,
        nivel: *mut c_void,
        profundidade: *mut c_void,
    ) -> c_int;
    fn ishtar_gerar_normal_agua(
        semente: i64,
        largura: c_int,
        altura_px: c_int,
        tempo: c_float,
        saida: *mut c_void,
    ) -> c_int;
    fn ishtar_gerar_material(
        material: c_int,
        semente: i64,
        largura: c_int,
        altura_px: c_int,
        escala_m: c_float,
        saida_cor: *mut c_void,
        saida_normal: *mut c_void,
    ) -> c_int;
    fn ishtar_definir_nucleos(n: c_int) -> c_int;
    fn ishtar_nucleos_atual() -> c_int;
    fn ishtar_definir_limites(
        panorama_largura: c_int,
        panorama_vagas: c_int,
        estrelas: c_int,
    ) -> c_int;
}

fn conferir_campos(campos: &CamposEnki) -> Result<usize, String> {
    // Teto de grade: com n ate 16384 o indice de celula e o indice
    // RGBA cabem no inteiro de 32 bits do nucleo Fortran em
    // qualquer CPU. O perfil de hardware nao aperta campos, quem
    // chama com o mundo na mao decide o orcamento da grade.
    if campos.n > 16384 {
        return Err(format!("grade acima do teto 16384: {}", campos.n));
    }
    let nn = campos.n.checked_mul(campos.n).ok_or("grade grande demais")?;
    nn.checked_mul(4).ok_or("grade grande demais para RGBA")?;
    if campos.n <= 1 {
        return Err("grade precisa de pelo menos 2 por 2".to_string());
    }
    for (nome, len) in [
        ("height", campos.height.len()),
        ("river", campos.river.len()),
        ("temp", campos.temp.len()),
        ("humid", campos.humid.len()),
        ("mask", campos.mask.len()),
    ] {
        if len != nn {
            return Err(format!("campo {nome} tem {len} celulas, esperado {nn}"));
        }
    }
    Ok(nn)
}

/// Regra da agua da Ishtar, calculada no Fortran a partir de
/// `height`, `river`, `mask`, mundo e mar, sem o campo `water` do
/// Enki: mar onde `height` abaixo do mar, lago em depressao fechada
/// por priority-flood com componente de area entre 18000 m2 e
/// 2,2 km2 na planicie ou 3,5 km2 acima de 120 m e profundidade
/// maxima de 70 m, rio onde `river` passa de 0,04 com nivel
/// `height + 0,5 + 2 river`. Quem chama pode conferir a concordancia
/// contra o `water` do `.bin` como teste, nunca como entrada.
pub fn superficie_agua(campos: &CamposEnki) -> Result<SuperficieAgua, String> {
    let nn = conferir_campos(campos)?;
    let mut nivel = vec![0f32; nn];
    let mut profundidade = vec![0f32; nn];
    let status = unsafe {
        ishtar_superficie_agua(
            campos.n as c_int,
            campos.mundo_m,
            campos.mar_m,
            campos.height.as_ptr() as *const c_void,
            campos.river.as_ptr() as *const c_void,
            campos.mask.as_ptr() as *const c_void,
            nivel.as_mut_ptr() as *mut c_void,
            profundidade.as_mut_ptr() as *mut c_void,
        )
    };
    if status != 0 {
        return Err(format!(
            "nucleo Fortran retornou status {status} na superficie de agua"
        ));
    }
    Ok(SuperficieAgua {
        nivel,
        profundidade,
    })
}


extern "C" {
    fn ishtar_sol_posicao(
        hora: f64,
        lat_graus: f64,
        decl_graus: f64,
        elev: *mut f64,
        azim: *mut f64,
    ) -> c_int;
    fn ishtar_sombra_solar(
        n: c_int,
        mundo_m: f64,
        height: *const c_void,
        mask: *const c_void,
        sol_elev: c_float,
        sol_azim: c_float,
        visibilidade: *mut c_void,
    ) -> c_int;
    fn ishtar_fluxo_agua(
        n: c_int,
        mundo_m: f64,
        height: *const c_void,
        river: *const c_void,
        mask: *const c_void,
        nivel: *const c_void,
        profundidade: *const c_void,
        manning: *const c_void,
        passos: c_int,
        vx: *mut c_void,
        vy: *mut c_void,
        h_final: *mut c_void,
        tempo_simulado: *mut f64,
        cfl_max: *mut f64,
    ) -> c_int;
    fn ishtar_sol_posicao_dia(
        hora: f64,
        lat_graus: f64,
        dia: c_int,
        longitude: f64,
        long_fuso: f64,
        hora_relogio: c_int,
        elev: *mut f64,
        azim: *mut f64,
    ) -> c_int;
}

/// Posicao do sol por angulo horario esferico, calculada no Fortran.
/// Latitude e declinacao em graus sao parametros declarados do mundo,
/// nao de um lugar real. Convencao: x leste, y da linha j sul, vetor
/// para o sol (cos elev cos azim, cos elev sin azim, sin elev) em
/// (x, y, cima). Hora solar local, sem equacao do tempo nem fuso.
/// Elevacao negativa e noite.
pub fn sol_posicao(hora: f64, lat_graus: f64, decl_graus: f64) -> (f32, f32) {
    let (mut elev, mut azim) = (0f64, 0f64);
    let status = unsafe {
        ishtar_sol_posicao(hora, lat_graus, decl_graus, &mut elev, &mut azim)
    };
    assert_eq!(status, 0, "sol_posicao no nucleo Fortran");
    (elev as f32, azim as f32)
}


/// Sol por latitude e dia do ano, declinacao pela formula do
/// especialista. Hora solar por padrao; `hora_relogio` liga a
/// equacao do tempo com longitude e fuso declarados.
pub fn sol_posicao_dia(
    hora: f64,
    lat_graus: f64,
    dia: i32,
    longitude: f64,
    long_fuso: f64,
    hora_relogio: bool,
) -> (f32, f32) {
    let (mut elev, mut azim) = (0f64, 0f64);
    let status = unsafe {
        ishtar_sol_posicao_dia(
            hora,
            lat_graus,
            dia as c_int,
            longitude,
            long_fuso,
            if hora_relogio { 1 } else { 0 },
            &mut elev,
            &mut azim,
        )
    };
    assert_eq!(status, 0, "sol_posicao_dia no nucleo Fortran");
    (elev as f32, azim as f32)
}

/// Mapa de Manning n(x,z) derivado dos campos disponiveis, regra
/// declarada com os valores do especialista: vegetacao umida
/// 0,070, pedra em encosta 0,040, cascalho de rio 0,030, terra
/// 0,025. Concreto 0,013 fica para objeto construido futuro.
pub fn mapa_manning(campos: &CamposEnki) -> Vec<f32> {
    let n = campos.n;
    if n <= 1 || campos.height.len() < n.saturating_mul(n) {
        return vec![0.025f32; n.saturating_mul(n)];
    }
    let celula = campos.mundo_m / (n - 1) as f64;
    let mut mapa = vec![0.025f32; n * n];
    for j in 0..n {
        for i in 0..n {
            let k = j * n + i;
            let i0 = i.saturating_sub(1);
            let i1 = (i + 1).min(n - 1);
            let j0 = j.saturating_sub(1);
            let j1 = (j + 1).min(n - 1);
            let dhdx = (campos.height[j * n + i1] - campos.height[j * n + i0]) as f64
                / ((i1 - i0) as f64 * celula);
            let dhdy = (campos.height[j1 * n + i] - campos.height[j0 * n + i]) as f64
                / ((j1 - j0) as f64 * celula);
            let incl = (dhdx * dhdx + dhdy * dhdy).sqrt();
            mapa[k] = if campos.humid[k] > 0.65 && incl < 0.35 {
                0.070
            } else if incl > 0.55 {
                0.040
            } else if campos.river[k] > 0.15 {
                0.030
            } else {
                0.025
            };
        }
    }
    mapa
}

/// Visibilidade do sol direto por celula, 0 sombra e 1 sol pleno,
/// oclusao do terreno na regiao inteira dos campos por varredura de
/// horizonte O(n^2) no Fortran. Fora da regiao nao oclui: sombra
/// longa vinda de fora pede halo de quem chama. Noite devolve zero.
pub fn sombra_solar(
    campos: &CamposEnki,
    sol_elev: f32,
    sol_azim: f32,
) -> Result<Vec<f32>, String> {
    let nn = conferir_campos(campos)?;
    let mut vis = vec![0f32; nn];
    let status = unsafe {
        ishtar_sombra_solar(
            campos.n as c_int,
            campos.mundo_m,
            campos.height.as_ptr() as *const c_void,
            campos.mask.as_ptr() as *const c_void,
            sol_elev,
            sol_azim,
            vis.as_mut_ptr() as *mut c_void,
        )
    };
    if status != 0 {
        return Err(format!("nucleo Fortran retornou status {status} na sombra"));
    }
    Ok(vis)
}


extern "C" {
    fn ishtar_sombra_copas(
        n: c_int,
        mundo_m: f64,
        height: *const c_void,
        mask: *const c_void,
        n_arv: c_int,
        arv_x: *const c_void,
        arv_y: *const c_void,
        arv_z: *const c_void,
        arv_r: *const c_void,
        sol_elev: c_float,
        sol_azim: c_float,
        visibilidade: *mut c_void,
    ) -> c_int;
}

/// Copa de arvore como esfera para a sombra: centro em metros
/// (x leste, y cima, z sul) e raio em metros. Quem espalha e o
/// Enki; aqui a copa so oclui, com transmitancia de folhagem
/// exp(-0,5 DAF caminho), DAF declarado no nucleo.
pub struct Copa {
    pub x: f32,
    pub y: f32,
    pub z: f32,
    pub raio: f32,
}

/// Multiplica a visibilidade pela sombra das copas, raio esfera
/// por celula com buckets de chunk de 64 m no Fortran.
pub fn sombra_copas(
    campos: &CamposEnki,
    copas: &[Copa],
    sol_elev: f32,
    sol_azim: f32,
    visibilidade: &mut [f32],
) -> Result<(), String> {
    let nn = conferir_campos(campos)?;
    if visibilidade.len() != nn {
        return Err("visibilidade com tamanho diferente dos campos".to_string());
    }
    if copas.is_empty() {
        return Ok(());
    }
    let (mut ax, mut ay, mut az, mut ar) = (
        Vec::with_capacity(copas.len()),
        Vec::with_capacity(copas.len()),
        Vec::with_capacity(copas.len()),
        Vec::with_capacity(copas.len()),
    );
    for c in copas {
        ax.push(c.x); ay.push(c.y); az.push(c.z); ar.push(c.raio);
    }
    let status = unsafe {
        ishtar_sombra_copas(
            campos.n as c_int,
            campos.mundo_m,
            campos.height.as_ptr() as *const c_void,
            campos.mask.as_ptr() as *const c_void,
            copas.len() as c_int,
            ax.as_ptr() as *const c_void,
            ay.as_ptr() as *const c_void,
            az.as_ptr() as *const c_void,
            ar.as_ptr() as *const c_void,
            sol_elev,
            sol_azim,
            visibilidade.as_mut_ptr() as *mut c_void,
        )
    };
    if status != 0 {
        return Err(format!("nucleo Fortran retornou status {status} nas copas"));
    }
    Ok(())
}

/// Campo de velocidade da agua da Ishtar em m/s por celula, vx leste
/// e vy sul, por aguas rasas bem balanceadas no Fortran: estado
/// (h, hu, hw), reconstrucao hidrostatica, fluxo de Rusanov, CFL 0,4
/// e atrito de Manning n = 0,03, equacoes de especialista anonimo
/// trazidas por Mateus. Lago parado sobre fundo irregular se mantem
/// parado, rio escoa morro abaixo, terra seca zero. Sem fonte de
/// entrada, o rio drena no tempo simulado; passos pelo orcamento da
/// regiao, com teto de trabalho por chamada.
pub struct FluxoAgua {
    pub vx: Vec<f32>,
    pub vy: Vec<f32>,
    /// Profundidade no fim dos passos e diagnosticos do criterio
    /// do especialista: tempo simulado e CFL maximo medido.
    pub profundidade_final: Vec<f32>,
    pub tempo_simulado: f64,
    pub cfl_max: f64,
}

impl FluxoAgua {
    pub fn velocidade(&self, k: usize) -> f32 {
        (self.vx[k] * self.vx[k] + self.vy[k] * self.vy[k]).sqrt()
    }
    pub fn maxima(&self) -> f32 {
        (0..self.vx.len()).map(|k| self.velocidade(k)).fold(0.0, f32::max)
    }
    pub fn media_molhada(&self, profundidade: &[f32]) -> f32 {
        let (mut soma, mut conta) = (0f64, 0usize);
        for k in 0..self.vx.len() {
            if profundidade.get(k).copied().unwrap_or(0.0) > 0.05 {
                soma += self.velocidade(k) as f64;
                conta += 1;
            }
        }
        if conta == 0 { 0.0 } else { (soma / conta as f64) as f32 }
    }
}

pub fn fluxo_agua(
    campos: &CamposEnki,
    superficie: &SuperficieAgua,
) -> Result<FluxoAgua, String> {
    let nn = conferir_campos(campos)?;
    if superficie.nivel.len() != nn || superficie.profundidade.len() != nn {
        return Err("superficie com tamanho diferente dos campos".to_string());
    }
    // Orcamento de trabalho: no maximo cerca de 3 milhoes de
    // celula-passo por chamada, para mundo grande nao travar a
    // janela. Regiao de streaming entra com grade menor e ganha
    // mais passos pelo mesmo teto.
    let passos = (3_000_000usize / nn.max(1)).clamp(6, 48) as c_int;
    let manning = mapa_manning(campos);
    let (mut vx, mut vy) = (vec![0f32; nn], vec![0f32; nn]);
    let mut profundidade_final = vec![0f32; nn];
    let mut tempo_simulado = 0f64;
    let mut cfl_max = 0f64;
    let status = unsafe {
        ishtar_fluxo_agua(
            campos.n as c_int,
            campos.mundo_m,
            campos.height.as_ptr() as *const c_void,
            campos.river.as_ptr() as *const c_void,
            campos.mask.as_ptr() as *const c_void,
            superficie.nivel.as_ptr() as *const c_void,
            superficie.profundidade.as_ptr() as *const c_void,
            manning.as_ptr() as *const c_void,
            passos,
            vx.as_mut_ptr() as *mut c_void,
            vy.as_mut_ptr() as *mut c_void,
            profundidade_final.as_mut_ptr() as *mut c_void,
            &mut tempo_simulado,
            &mut cfl_max,
        )
    };
    if status != 0 {
        return Err(format!("nucleo Fortran retornou status {status} no fluxo"));
    }
    Ok(FluxoAgua { vx, vy, profundidade_final, tempo_simulado, cfl_max })
}


extern "C" {
    fn ishtar_detectar_quedas(
        n: c_int,
        mundo_m: f64,
        nivel: *const c_void,
        profundidade: *const c_void,
        vx: *const c_void,
        vy: *const c_void,
        saida: *mut c_void,
        max_saida: c_int,
        conta: *mut c_int,
    ) -> c_int;
}

/// Queda dagua detectada no Fortran: borda onde o nivel da Ishtar
/// cai bruscamente ao longo do fluxo dela. Posicao em metros no
/// mundo, topo e fundo em metros, direcao unitaria da vazao,
/// vazao aproximada Q = max(u.d, 0,15) h celula em m3/s.
#[derive(Clone, Copy, Debug)]
pub struct Queda {
    pub x: f32,
    pub z: f32,
    pub topo: f32,
    pub fundo: f32,
    pub dir_x: f32,
    pub dir_z: f32,
    pub vazao: f32,
    pub largura: f32,
    pub velocidade: f32,
    pub altura: f32,
}

/// Detecta quedas na superficie e no fluxo da Ishtar, ordenadas da
/// maior vazao para a menor, com teto de saida declarado por quem
/// chama. Corredeira suave abaixo do limiar continua superficie
/// animada, sem lamina nem goticula.
pub fn detectar_quedas(
    campos: &CamposEnki,
    superficie: &SuperficieAgua,
    fluxo: &FluxoAgua,
    max_saida: usize,
) -> Result<Vec<Queda>, String> {
    let nn = conferir_campos(campos)?;
    if superficie.nivel.len() != nn
        || superficie.profundidade.len() != nn
        || fluxo.vx.len() != nn
        || fluxo.vy.len() != nn
    {
        return Err("superficie ou fluxo com tamanho diferente dos campos".to_string());
    }
    let mut bruto = vec![0f32; max_saida * 10];
    let mut conta = 0 as c_int;
    let status = unsafe {
        ishtar_detectar_quedas(
            campos.n as c_int,
            campos.mundo_m,
            superficie.nivel.as_ptr() as *const c_void,
            superficie.profundidade.as_ptr() as *const c_void,
            fluxo.vx.as_ptr() as *const c_void,
            fluxo.vy.as_ptr() as *const c_void,
            bruto.as_mut_ptr() as *mut c_void,
            max_saida as c_int,
            &mut conta,
        )
    };
    if status != 0 {
        return Err(format!("nucleo Fortran retornou status {status} nas quedas"));
    }
    let total = (conta.max(0) as usize).min(max_saida);
    let mut quedas: Vec<Queda> = (0..total)
        .map(|k| {
            let b = &bruto[k * 10..k * 10 + 10];
            Queda {
                x: b[0], z: b[1], topo: b[2], fundo: b[3],
                dir_x: b[4], dir_z: b[5], vazao: b[6], largura: b[7],
                velocidade: b[8], altura: b[9],
            }
        })
        .collect();
    quedas.sort_by(|a, b| b.vazao.total_cmp(&a.vazao));
    Ok(quedas)
}

/// Mapa de normais da agua da Ishtar, RGBA8 com normal codificada em
/// RGB, do gradiente analitico das ondas com dispersao. E a normal
/// que a superficie 3D do EET usa, junto da textura de cor da agua.
pub fn mapa_normal_agua(
    semente: i64,
    largura: u32,
    altura: u32,
    tempo: f32,
) -> Result<Textura, String> {
    let total = bytes_rgba(largura, altura)?;
    let inicio = Instant::now();
    let mut rgba = vec![0u8; total];
    let status = unsafe {
        ishtar_gerar_normal_agua(
            semente,
            largura as c_int,
            altura as c_int,
            tempo,
            rgba.as_mut_ptr() as *mut c_void,
        )
    };
    if status != 0 {
        return Err(format!(
            "nucleo Fortran retornou status {status} no mapa de normais"
        ));
    }
    let mut pedido = Pedido::novo(Tipo::Agua, semente, largura, altura);
    pedido.tempo = tempo;
    Ok(Textura {
        pedido,
        rgba,
        tempo_geracao: inicio.elapsed(),
    })
}


/// Material procedural da Ishtar, pedido de Mateus em 2026-12-29:
/// textura por superficie em vez de cor chapada. A ordem e
/// contrato com o Fortran.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
#[repr(i32)]
pub enum Material {
    Grama = 1,
    Terra = 2,
    Areia = 3,
    Pedra = 4,
    Rocha = 5,
    Neve = 6,
    Tronco = 7,
    Copa = 8,
    Folha = 9,
}

impl Material {
    pub fn nome(self) -> &'static str {
        match self {
            Material::Grama => "grama",
            Material::Terra => "terra",
            Material::Areia => "areia",
            Material::Pedra => "pedra",
            Material::Rocha => "rocha",
            Material::Neve => "neve",
            Material::Tronco => "tronco",
            Material::Copa => "copa",
            Material::Folha => "folha",
        }
    }
    pub fn de_nome(nome: &str) -> Option<Material> {
        Material::todos().into_iter().find(|m| m.nome() == nome)
    }
    pub fn todos() -> [Material; 9] {
        [
            Material::Grama, Material::Terra, Material::Areia,
            Material::Pedra, Material::Rocha, Material::Neve,
            Material::Tronco, Material::Copa, Material::Folha,
        ]
    }
}

/// Cor e normal de um material, tile periodico fechando nas
/// bordas, normal derivada do campo de altura do material.
pub struct TexturaMaterial {
    pub material: Material,
    pub cor: Textura,
    pub normal: Textura,
}

/// Material conferindo o teto do perfil antes de gerar.
pub fn gerar_material_com_limites(
    material: Material,
    semente: i64,
    largura: u32,
    altura: u32,
    escala_m: f32,
    limites: &LimitesHardware,
) -> Result<TexturaMaterial, String> {
    limites.validar_dimensoes(largura, altura)?;
    gerar_material(material, semente, largura, altura, escala_m)
}

pub fn gerar_material(
    material: Material,
    semente: i64,
    largura: u32,
    altura: u32,
    escala_m: f32,
) -> Result<TexturaMaterial, String> {
    if !escala_m.is_finite() || escala_m <= 0.0 {
        return Err("escala invalida no material".to_string());
    }
    let total = bytes_rgba(largura, altura)?;
    let inicio = Instant::now();
    let mut cor = vec![0u8; total];
    let mut normal = vec![0u8; total];
    let status = unsafe {
        ishtar_gerar_material(
            material as c_int,
            semente,
            largura as c_int,
            altura as c_int,
            escala_m,
            cor.as_mut_ptr() as *mut c_void,
            normal.as_mut_ptr() as *mut c_void,
        )
    };
    if status != 0 {
        return Err(format!("nucleo Fortran retornou status {status} no material"));
    }
    let tempo = inicio.elapsed();
    let pedido = Pedido::novo(Tipo::Classificacao, semente, largura, altura);
    Ok(TexturaMaterial {
        material,
        cor: Textura { pedido, rgba: cor, tempo_geracao: tempo },
        normal: Textura { pedido, rgba: normal, tempo_geracao: tempo },
    })
}

/// Detalhe de material por hash da posicao no mundo, em
/// metros: detalhe e fundo perguntam a mesma funcao na
/// mesma posicao e quebram igual dos dois lados da borda
/// da regiao, sem segunda copia de ruido por malha.
/// Deterministico por semente, sempre em 0..1.
pub fn detalhe_mundo(semente: i64, x_m: f32, z_m: f32, escala_m: f32) -> f32 {
    let escala = if escala_m > 0.0 { escala_m } else { 1.0 };
    let ix = (x_m / escala).floor() as i64;
    let iz = (z_m / escala).floor() as i64;
    let mut h = (semente as u64) ^ (ix as u64).wrapping_mul(0x9e37_79b1) ^ (iz as u64).wrapping_mul(0x85eb_ca77);
    h ^= h >> 29; h = h.wrapping_mul(0xbf58_476d_1ce4_e5b9); h ^= h >> 32;
    (h & 0xffff) as f32 / 65535.0
}

/// Chave de tile de textura por chunk: regerar so o tile
/// tocado, cache por tile com teto no mecanismo. Tile e
/// quadrado de `lado_m` metros alinhado a grade do mundo,
/// entao detalhe e fundo pedem o mesmo tile na borda.
pub fn chave_tile(x_m: f32, z_m: f32, lado_m: f32) -> (i64, i64) {
    let lado = if lado_m > 0.0 { lado_m } else { 512.0 };
    ((x_m / lado).floor() as i64, (z_m / lado).floor() as i64)
}

/// Agua em duas escalas, separacao declarada: campo
/// cientifico do Fortran manda em nivel, fluxo e onda;
/// efeito local de queda, lamina no labio e particula no
/// poco, e apresentacao ancorada na vazao ja calculada,
/// desligavel por distancia sem tocar rio nem lago.
pub struct AguaDuasEscalas {
    pub vazao_m3_s: f64,
    pub lamina_labio: bool,
    pub particula_poco: bool,
}
impl AguaDuasEscalas {
    pub fn por_distancia(vazao_m3_s: f64, distancia_m: f32) -> Self {
        Self { vazao_m3_s, lamina_labio: distancia_m < 800.0, particula_poco: distancia_m < 400.0 }
    }
}

/// Limite de nucleos do OpenMP no nucleo Fortran: vale para os
/// lacos paralelos de geracao, ceu, sombra, fluxo e material.
/// Devolve o aplicado. GPU e processo externo nao sao limitados
/// por aqui.
pub fn definir_nucleos(n: usize) -> usize {
    unsafe { ishtar_definir_nucleos(n.max(1) as c_int).max(1) as usize }
}

pub fn nucleos_atual() -> usize {
    unsafe { ishtar_nucleos_atual().max(1) as usize }
}

/// Tetos do panorama de astronomia no nucleo Fortran: largura,
/// vagas do cache dele e numero de estrelas. E onde o perfil
/// minimo economiza de verdade, de 4 panoramas de 1024x512 para
/// 1 de 512x256. Valores sao presos em faixas seguras no nucleo.
pub fn definir_limites_nucleo(panorama_largura: u32, panorama_vagas: usize, estrelas: usize) {
    unsafe {
        ishtar_definir_limites(
            panorama_largura.clamp(128, 4096) as c_int,
            panorama_vagas.clamp(1, 4) as c_int,
            estrelas.min(60000) as c_int,
        );
    }
}

/// Gera textura de tipo, ou tipo iluminado, direto dos campos do Enki.
/// O calculo continua no Fortran, inclusive a agua pela regra da
/// Ishtar. Limiares de bioma sao escolha artistica declarada no
/// nucleo, para ajustar contra o `biomes.rs`.
pub fn gerar_campos(
    campos: &CamposEnki,
    iluminar: bool,
    sol_elev: f32,
    sol_azim: f32,
) -> Result<Textura, String> {
    gerar_campos_modo(campos, if iluminar { 1 } else { 0 }, sol_elev, sol_azim)
}

/// Tipo iluminado sem a sombra do terreno do nucleo, para quem
/// aplica a visibilidade completa, terreno mais copas, por fora
/// sem contar a sombra duas vezes.
pub fn gerar_campos_sem_sombra(
    campos: &CamposEnki,
    sol_elev: f32,
    sol_azim: f32,
) -> Result<Textura, String> {
    gerar_campos_modo(campos, 2, sol_elev, sol_azim)
}

fn gerar_campos_modo(
    campos: &CamposEnki,
    iluminar: c_int,
    sol_elev: f32,
    sol_azim: f32,
) -> Result<Textura, String> {
    let nn = conferir_campos(campos)?;
    let inicio = Instant::now();
    let mut rgba = vec![0u8; nn * 4];
    let status = unsafe {
        ishtar_gerar_campos(
            campos.n as c_int,
            campos.mundo_m,
            campos.mar_m,
            campos.height.as_ptr() as *const c_void,
            campos.river.as_ptr() as *const c_void,
            campos.temp.as_ptr() as *const c_void,
            campos.humid.as_ptr() as *const c_void,
            campos.mask.as_ptr() as *const c_void,
            iluminar,
            sol_elev,
            sol_azim,
            rgba.as_mut_ptr() as *mut c_void,
        )
    };
    if status != 0 {
        return Err(format!("nucleo Fortran retornou status {status} nos campos"));
    }
    Ok(Textura {
        pedido: Pedido {
            tipo: if iluminar != 0 {
                Tipo::Iluminacao
            } else {
                Tipo::Classificacao
            },
            semente: 0,
            largura: campos.n as u32,
            altura: campos.n as u32,
            tempo: 0.0,
            sol_elev,
            sol_azim,
            genero_nuvem: GeneroNuvem::SemNuvem,
            tempo_atm: None,
            astronomia: None,
            vis_feixe: [1.0; 4],
        },
        rgba,
        tempo_geracao: inicio.elapsed(),
    })
}

/// Tipo iluminado somando a direta de cada sol, receita dos
/// amigos em 2026-12-29: Ld = rho/pi soma_k Ek Tatm,k Tnuvem,k
/// Vk max(0, N.sk), com Vk a fracao do disco k visivel por
/// celula, sombra de terreno e copas daquele sol. Um sol branco
/// de intensidade 1 com a visibilidade dele reproduz o caminho
/// iluminado de antes.
pub fn gerar_campos_sois(
    campos: &CamposEnki,
    sois: &[SolIluminacao],
    visibilidades: &[Vec<f32>],
) -> Result<Textura, String> {
    let nn = conferir_campos(campos)?;
    if sois.is_empty() || sois.len() > 4 || visibilidades.len() != sois.len() {
        return Err("gerar_campos_sois precisa de 1 a 4 sois e uma visibilidade por sol".to_string());
    }
    for vis in visibilidades {
        if vis.len() != nn {
            return Err("visibilidade de sol com tamanho diferente da grade".to_string());
        }
    }
    let elevs: Vec<f32> = sois.iter().map(|s| s.elevacao_rad).collect();
    let azims: Vec<f32> = sois.iter().map(|s| s.azimute_rad).collect();
    let intens: Vec<f32> = sois.iter().map(|s| s.intensidade_relativa).collect();
    let cores: Vec<f32> = sois.iter().flat_map(|s| s.cor).collect();
    let vis_junta: Vec<f32> = visibilidades.iter().flat_map(|v| v.iter().copied()).collect();
    let inicio = Instant::now();
    let mut rgba = vec![0u8; nn * 4];
    let status = unsafe {
        ishtar_gerar_campos_sois(
            campos.n as c_int,
            campos.mundo_m,
            campos.mar_m,
            campos.height.as_ptr() as *const c_void,
            campos.river.as_ptr() as *const c_void,
            campos.temp.as_ptr() as *const c_void,
            campos.humid.as_ptr() as *const c_void,
            campos.mask.as_ptr() as *const c_void,
            sois.len() as c_int,
            elevs.as_ptr(),
            azims.as_ptr(),
            intens.as_ptr(),
            cores.as_ptr(),
            vis_junta.as_ptr(),
            rgba.as_mut_ptr() as *mut c_void,
        )
    };
    if status != 0 {
        return Err(format!("nucleo Fortran retornou status {status} nos campos por sol"));
    }
    Ok(Textura {
        pedido: Pedido {
            tipo: Tipo::Iluminacao,
            semente: 0,
            largura: campos.n as u32,
            altura: campos.n as u32,
            tempo: 0.0,
            sol_elev: sois[0].elevacao_rad,
            sol_azim: sois[0].azimute_rad,
            genero_nuvem: GeneroNuvem::SemNuvem,
            tempo_atm: None,
            astronomia: None,
            vis_feixe: [1.0; 4],
        },
        rgba,
        tempo_geracao: inicio.elapsed(),
    })
}

/// Marca de uma arvore ja gerada pelo Enki, pronta para apresentacao.
/// `i` e `j` sao a celula no mundo, na mesma grade da textura base
/// (coluna e linha, indice `j * largura + i`). `especie` e o nome vindo
/// do catalogo do Enki e `escala` e o tamanho relativo da arvore.
/// A Ishtar nao decide onde a arvore nasce nem se ela pode nascer:
/// espalhamento, aptidao e tolerancia sao do Enki.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct MarcaArvore {
    pub i: usize,
    pub j: usize,
    pub especie: &'static str,
    pub escala: f32,
}

/// Cor de copa do marcador, tabela de apresentacao por nome de especie
/// do catalogo do Enki. Especie desconhecida cai numa cor padrao, para
/// especie nova do Enki aparecer no mapa antes de ganhar cor propria.
pub fn cor_copa(especie: &str) -> [u8; 3] {
    match especie {
        "PineTree" => [34, 84, 48],
        "BirchTree" => [96, 150, 70],
        "BirchTree_Autumn" => [196, 128, 44],
        "CommonTree" => [52, 118, 52],
        "PalmTree" => [66, 168, 92],
        "Willow" => [88, 146, 84],
        _ => [128, 160, 96],
    }
}

fn hash_marca(semente: i64, x: i64, y: i64) -> f32 {
    let mut h = (semente as u64)
        ^ (x as u64).wrapping_mul(0x9E3779B97F4A7C15)
        ^ (y as u64).wrapping_mul(0xC2B2AE3D27D4EB4F);
    h ^= h >> 29;
    h = h.wrapping_mul(0xBF58476D1CE4E5B9);
    h ^= h >> 32;
    (h % 10000) as f32 / 10000.0
}

/// Desenha as arvores geradas pelo Enki sobre uma textura base, como
/// marcador circular de copa: circulo cheio na cor da especie, borda
/// mais escura, raio pela escala da arvore e pelo tamanho da textura.
/// Com `atenuar_fundo`, o fundo escurece antes, para a copa destacar.
/// Marca fora da textura e recortada sem erro e escala invalida
/// (nao finita ou nao positiva) vale 1. So apresentacao: nenhuma
/// logica de espalhamento, aptidao ou tolerancia mora aqui.
pub fn desenhar_arvores(mut base: Textura, marcas: &[MarcaArvore], atenuar_fundo: bool) -> Textura {
    let largura = base.pedido.largura as usize;
    let altura = base.pedido.altura as usize;
    if largura == 0 || altura == 0 {
        return base;
    }
    if atenuar_fundo {
        for px in base.rgba.chunks_exact_mut(4) {
            px[0] = (px[0] as f32 * 0.55) as u8;
            px[1] = (px[1] as f32 * 0.55) as u8;
            px[2] = (px[2] as f32 * 0.55) as u8;
        }
    }
    let menor_lado = largura.min(altura) as f32;
    let raio_base = ((menor_lado / 256.0) * 1.7).max(1.2);
    for marca in marcas {
        let escala = if marca.escala.is_finite() && marca.escala > 0.0 {
            marca.escala
        } else {
            1.0
        };
        let raio = ((raio_base * escala).ceil() as i64).clamp(1, menor_lado.ceil() as i64);
        if marca.i >= largura + raio as usize || marca.j >= altura + raio as usize {
            continue;
        }
        let copa = cor_copa(marca.especie);
        // Copa texturizada: aglomerados por hash de bloco e grao
        // por pixel, borda irregular por angulo, tronco curto
        // marrom embaixo do centro. Centro mantem a cor da
        // especie exata, contrato dos testes e da legenda.
        let semente_marca = (marca.i as i64 * 73856093)
            ^ (marca.j as i64 * 19349663)
            ^ (marca.especie.len() as i64 * 83492791);
        for dj in -raio..=raio + raio / 2 {
            for di in -raio..=raio {
                let ang = (dj as f32).atan2(di as f32);
                let irregular = 0.82
                    + 0.30 * hash_marca(semente_marca, (ang * 4.0) as i64, 7);
                if dj <= raio
                    && (di * di + dj * dj) as f32
                        > (raio as f32 * irregular) * (raio as f32 * irregular)
                {
                    continue;
                }
                if dj > raio && di.abs() > (raio / 5).max(1) {
                    continue;
                }
                let i = marca.i as i64 + di;
                let j = marca.j as i64 + dj;
                if i < 0 || j < 0 || i >= largura as i64 || j >= altura as i64 {
                    continue;
                }
                let k = (j as usize * largura + i as usize) * 4;
                if k + 3 >= base.rgba.len() {
                    continue;
                }
                if dj > raio {
                    let casca = 0.75
                        + 0.45 * hash_marca(semente_marca, di * 3, dj);
                    base.rgba[k] = (96.0 * casca).min(255.0) as u8;
                    base.rgba[k + 1] = (62.0 * casca).min(255.0) as u8;
                    base.rgba[k + 2] = (38.0 * casca).min(255.0) as u8;
                    base.rgba[k + 3] = 255;
                    continue;
                }
                let bloco = hash_marca(
                    semente_marca,
                    di.div_euclid(2),
                    dj.div_euclid(2),
                );
                let grao = hash_marca(semente_marca, di * 7, dj * 13);
                let borda = di * di + dj * dj > (raio - 1) * (raio - 1);
                let fator = if di == 0 && dj == 0 {
                    1.0
                } else if borda {
                    0.55 + 0.25 * bloco
                } else {
                    0.68 + 0.55 * bloco + 0.22 * grao
                };
                base.rgba[k] = (copa[0] as f32 * fator).min(255.0) as u8;
                base.rgba[k + 1] = (copa[1] as f32 * fator).min(255.0) as u8;
                base.rgba[k + 2] = (copa[2] as f32 * fator).min(255.0) as u8;
                base.rgba[k + 3] = 255;
            }
        }
    }
    base
}

impl Textura {
    /// Pacote com payload comprimido: mesmo cabecalho v3 de 52 bytes,
    /// byte comprimido igual a 1, hash do payload original e payload no
    /// formato filtro por linha mais LZ77 descrito em `comprimir`.
    /// Cache e transmissao continuam exatos: a compressao e sem perda
    /// e a ida e volta e conferida no smoke.
    pub fn serializar_comprimido_conferido(&self) -> Result<Vec<u8>, String> {
        if self.rgba.len() > u32::MAX as usize {
            return Err("payload acima do u32 do cabecalho do pacote".to_string());
        }
        Ok(self.serializar_comprimido())
    }

    pub fn serializar_comprimido(&self) -> Vec<u8> {
        assert!(
            self.rgba.len() <= u32::MAX as usize,
            "payload acima do u32 do cabecalho do pacote, use serializar_comprimido_conferido"
        );
        let comprimido = comprimir(&self.rgba, self.pedido.largura as usize);
        let mut out = Vec::with_capacity(52 + comprimido.len());
        out.extend_from_slice(b"ISHT");
        out.extend_from_slice(&3u16.to_le_bytes());
        out.push(self.pedido.tipo as u8);
        out.push(1);
        out.extend_from_slice(&self.pedido.largura.to_le_bytes());
        out.extend_from_slice(&self.pedido.altura.to_le_bytes());
        out.extend_from_slice(&self.pedido.semente.to_le_bytes());
        out.extend_from_slice(&self.pedido.tempo.to_le_bytes());
        out.extend_from_slice(&self.pedido.sol_elev.to_le_bytes());
        out.extend_from_slice(&self.pedido.sol_azim.to_le_bytes());
        out.extend_from_slice(&(comprimido.len() as u32).to_le_bytes());
        out.extend_from_slice(&fnv1a64(&self.rgba).to_le_bytes());
        out.extend_from_slice(&(self.pedido.genero_nuvem as i32).to_le_bytes());
        out.extend_from_slice(&comprimido);
        out
    }
}

/// Compressao sem perda do RGBA: filtro Sub ou Up por linha, escolhido
/// pela menor soma de residuos com sinal, depois LZ77 guloso com tabela
/// hash de 3 bytes e janela de 65535. Formato do fluxo LZ: byte de
/// controle menor que 128 e corrida literal de controle mais 1 bytes;
/// maior ou igual a 128 e casamento de controle menos 128 mais 3 bytes
/// com deslocamento u16 little-endian em seguida.
pub fn comprimir(rgba: &[u8], largura_px: usize) -> Vec<u8> {
    let linha = largura_px * 4;
    if linha == 0 || rgba.len() % linha != 0 {
        return lz77_comprimir(rgba);
    }
    let mut filtrado = Vec::with_capacity(rgba.len() + rgba.len() / linha);
    // Buffers de linha reutilizados: alocar dois Vec por linha
    // custava tempo e fragmentava em maquina pequena.
    let mut sub = vec![0u8; linha];
    let mut up = vec![0u8; linha];
    for (y, row) in rgba.chunks_exact(linha).enumerate() {
        let anterior: Option<&[u8]> = if y == 0 {
            None
        } else {
            Some(&rgba[(y - 1) * linha..y * linha])
        };
        for i in 0..linha {
            let esq = if i >= 4 { row[i - 4] } else { 0 };
            sub[i] = row[i].wrapping_sub(esq);
            let cima = anterior.map(|a| a[i]).unwrap_or(0);
            up[i] = row[i].wrapping_sub(cima);
        }
        let custo = |v: &[u8]| -> u64 {
            v.iter().map(|&b| (b as i8).unsigned_abs() as u64).sum()
        };
        if custo(&sub) <= custo(&up) {
            filtrado.push(1);
            filtrado.extend_from_slice(&sub);
        } else {
            filtrado.push(2);
            filtrado.extend_from_slice(&up);
        }
    }
    lz77_comprimir(&filtrado)
}

/// Inverso exato de `comprimir`.
pub fn descomprimir(dados: &[u8], largura_px: usize, altura_px: usize) -> Result<Vec<u8>, String> {
    let largura32 = u32::try_from(largura_px).map_err(|_| "largura grande demais")?;
    let altura32 = u32::try_from(altura_px).map_err(|_| "altura grande demais")?;
    let total = bytes_rgba(largura32, altura32)?;
    let linha = largura_px * 4;
    let esperado = altura_px
        .checked_mul(linha + 1)
        .ok_or("tamanho descomprimido grande demais")?;
    let filtrado = lz77_descomprimir(dados, esperado)?;
    if filtrado.len() != esperado {
        return Err("tamanho descomprimido nao confere".to_string());
    }
    let mut rgba = vec![0u8; total];
    for y in 0..altura_px {
        let filtro = filtrado[y * (linha + 1)];
        let row = &filtrado[y * (linha + 1) + 1..(y + 1) * (linha + 1)];
        for i in 0..linha {
            let esq = if i >= 4 { rgba[y * linha + i - 4] } else { 0 };
            let cima = if y > 0 { rgba[(y - 1) * linha + i] } else { 0 };
            rgba[y * linha + i] = match filtro {
                1 => row[i].wrapping_add(esq),
                2 => row[i].wrapping_add(cima),
                outro => return Err(format!("filtro desconhecido {outro}")),
            };
        }
    }
    Ok(rgba)
}

fn lz77_comprimir(dados: &[u8]) -> Vec<u8> {
    const HASH_BITS: u32 = 15;
    // Posicoes em u32 com sentinela: metade da memoria auxiliar
    // em CPU de 64 bits e o mesmo formato no fio. Payload acima
    // de 4 GiB nao existe no pacote, o cabecalho e u32.
    const NENHUMA: u32 = u32::MAX;
    let mut tabela = vec![NENHUMA; 1 << HASH_BITS];
    // Anel de ligacoes da janela: candidato util esta a no maximo
    // 65535 bytes atras, entao 65536 posicoes bastam para qualquer
    // textura. Antes eram 4 bytes auxiliares por byte filtrado, o
    // maior custo de memoria do pacote em maquina pequena. A saida
    // nao muda: posicao fora da janela ja era descartada e o anel
    // so sobrescreve ligacao que acabou de sair dela.
    const ANEL: usize = 65536;
    let mut anterior = vec![NENHUMA; ANEL];
    let hash = |i: usize| -> usize {
        let v = (dados[i] as u32) << 16 | (dados[i + 1] as u32) << 8 | dados[i + 2] as u32;
        (v.wrapping_mul(0x9E3779B1) >> (32 - HASH_BITS)) as usize
    };
    let mut out = Vec::with_capacity(dados.len() / 2);
    let mut i = 0usize;
    let mut literal_ini = 0usize;
    let emitir_literal = |out: &mut Vec<u8>, dados: &[u8], ini: usize, fim: usize| {
        let mut p = ini;
        while p < fim {
            let n = (fim - p).min(128);
            out.push((n - 1) as u8);
            out.extend_from_slice(&dados[p..p + n]);
            p += n;
        }
    };
    while i + 3 <= dados.len() {
        let h = hash(i);
        let mut cand = tabela[h];
        anterior[i % ANEL] = cand;
        tabela[h] = i as u32;
        let mut melhor_len = 0usize;
        let mut melhor_off = 0usize;
        let mut tentativas = 0;
        while cand != NENHUMA && i - cand as usize <= 65535 && tentativas < 8 {
            let pos = cand as usize;
            let max_len = (dados.len() - i).min(130);
            let mut len = 0;
            while len < max_len && dados[pos + len] == dados[i + len] {
                len += 1;
            }
            if len > melhor_len {
                melhor_len = len;
                melhor_off = i - pos;
                if len >= 130 {
                    break;
                }
            }
            cand = anterior[pos % ANEL];
            tentativas += 1;
        }
        if melhor_len >= 4 {
            emitir_literal(&mut out, dados, literal_ini, i);
            out.push((128 + melhor_len - 3) as u8);
            out.extend_from_slice(&(melhor_off as u16).to_le_bytes());
            let fim = i + melhor_len;
            i += 1;
            while i < fim && i + 3 <= dados.len() {
                let h = hash(i);
                anterior[i % ANEL] = tabela[h];
                tabela[h] = i as u32;
                i += 1;
            }
            i = fim;
            literal_ini = i;
        } else {
            i += 1;
        }
    }
    emitir_literal(&mut out, dados, literal_ini, dados.len());
    out
}

fn lz77_descomprimir(dados: &[u8], esperado: usize) -> Result<Vec<u8>, String> {
    let mut out = Vec::with_capacity(esperado);
    let mut i = 0usize;
    while i < dados.len() {
        let controle = dados[i];
        i += 1;
        if controle < 128 {
            let n = controle as usize + 1;
            if i + n > dados.len() {
                return Err("literal truncado".to_string());
            }
            if n > esperado.saturating_sub(out.len()) {
                return Err("expansao alem do tamanho esperado".to_string());
            }
            out.extend_from_slice(&dados[i..i + n]);
            i += n;
        } else {
            let n = controle as usize - 128 + 3;
            if i + 2 > dados.len() {
                return Err("casamento truncado".to_string());
            }
            let off = u16::from_le_bytes([dados[i], dados[i + 1]]) as usize;
            i += 2;
            if off == 0 || off > out.len() {
                return Err("deslocamento invalido".to_string());
            }
            if n > esperado.saturating_sub(out.len()) {
                return Err("expansao alem do tamanho esperado".to_string());
            }
            let ini = out.len() - off;
            for k in 0..n {
                let b = out[ini + k];
                out.push(b);
            }
        }
    }
    Ok(out)
}
