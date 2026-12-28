//! Ishtar Open Shaders-Processor.
//!
//! Mecanismo Rust da ferramenta: recebe pedidos, mantem cache por chave,
//! chama o nucleo Fortran via C ABI e serializa o buffer pronto para
//! transmitir ao client. O calculo de tipo, ceu, iluminacao e agua vive
//! em `fortran/ishtar.f90`, por pedido da Haruna.

use std::collections::{HashMap, VecDeque};
use std::ffi::{c_float, c_int, c_void};
use std::time::{Duration, Instant};

extern "C" {
    fn ishtar_versao() -> c_int;
    fn ishtar_gerar(
        tipo: c_int,
        semente: i64,
        largura: c_int,
        altura: c_int,
        tempo: c_float,
        sol_elev: c_float,
        sol_azim: c_float,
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

#[derive(Clone, Copy, Debug)]
pub struct Pedido {
    pub tipo: Tipo,
    pub semente: i64,
    pub largura: u32,
    pub altura: u32,
    pub tempo: f32,
    pub sol_elev: f32,
    pub sol_azim: f32,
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
        }
    }
    fn chave(&self) -> Chave {
        Chave {
            tipo: self.tipo,
            semente: self.semente,
            largura: self.largura,
            altura: self.altura,
            tempo: self.tempo.to_bits(),
            sol_elev: self.sol_elev.to_bits(),
            sol_azim: self.sol_azim.to_bits(),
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
    /// Formato: "ISHT" | versao u16 | tipo u8 | reservado u8 |
    /// largura u32 | altura u32 | semente i64 | tempo f32 | sol_elev f32 |
    /// sol_azim f32 | tamanho_payload u32 | fnv1a64 u64 | payload.
    pub fn serializar(&self) -> Vec<u8> {
        let mut out = Vec::with_capacity(48 + self.rgba.len());
        out.extend_from_slice(b"ISHT");
        out.extend_from_slice(&1u16.to_le_bytes());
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

pub fn gerar(pedido: Pedido) -> Result<Textura, String> {
    if pedido.largura == 0 || pedido.altura == 0 {
        return Err("dimensao zero".to_string());
    }
    let inicio = Instant::now();
    let mut rgba = vec![0u8; (pedido.largura as usize) * (pedido.altura as usize) * 4];
    let status = unsafe {
        ishtar_gerar(
            pedido.tipo as c_int,
            pedido.semente,
            pedido.largura as c_int,
            pedido.altura as c_int,
            pedido.tempo,
            pedido.sol_elev,
            pedido.sol_azim,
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
        outro => Err(format!("nucleo Fortran retornou status {outro}")),
    }
}

/// Mecanismo com fila simples e cache por chave completa do pedido.
/// No Temenanki-Server futuro, a fila vira o ponto onde os pedidos dos
/// clients entram e o cache evita recalcular textura ja transmitida.
pub struct Mecanismo {
    fila: VecDeque<Pedido>,
    cache: HashMap<Chave, Textura>,
    pub acertos: u64,
    pub faltas: u64,
}

impl Default for Mecanismo {
    fn default() -> Self {
        Self::novo()
    }
}

impl Mecanismo {
    pub fn novo() -> Self {
        Mecanismo {
            fila: VecDeque::new(),
            cache: HashMap::new(),
            acertos: 0,
            faltas: 0,
        }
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
        let chave = pedido.chave();
        if let Some(textura) = self.cache.get(&chave) {
            self.acertos += 1;
            return Ok((textura.clone(), true));
        }
        self.faltas += 1;
        let textura = gerar(pedido)?;
        self.cache.insert(chave, textura.clone());
        Ok((textura, false))
    }

    pub fn itens_cache(&self) -> usize {
        self.cache.len()
    }
}

/// PNG minimo sem dependencias: blocos stored no zlib, filtro zero.
/// Serve para amostra e preview; o caminho de transmissao usa serializar().
pub fn escrever_png(textura: &Textura, caminho: &std::path::Path) -> std::io::Result<()> {
    let (w, h) = (textura.pedido.largura, textura.pedido.altura);
    let mut bruto = Vec::with_capacity((w as usize * 4 + 1) * h as usize);
    for y in 0..h as usize {
        bruto.push(0u8);
        let ini = y * w as usize * 4;
        bruto.extend_from_slice(&textura.rgba[ini..ini + w as usize * 4]);
    }
    let mut zlib = vec![0x78u8, 0x01];
    for bloco in bruto.chunks(65535) {
        let ultimo = bloco.as_ptr() as usize + bloco.len() == bruto.as_ptr() as usize + bruto.len();
        zlib.push(if ultimo { 1 } else { 0 });
        zlib.extend_from_slice(&(bloco.len() as u16).to_le_bytes());
        zlib.extend_from_slice(&(!(bloco.len() as u16)).to_le_bytes());
        zlib.extend_from_slice(bloco);
    }
    zlib.extend_from_slice(&adler32(&bruto).to_be_bytes());

    let mut png = Vec::new();
    png.extend_from_slice(b"\x89PNG\r\n\x1a\n");
    let mut ihdr = Vec::new();
    ihdr.extend_from_slice(&w.to_be_bytes());
    ihdr.extend_from_slice(&h.to_be_bytes());
    ihdr.extend_from_slice(&[8, 6, 0, 0, 0]);
    bloco_png(&mut png, b"IHDR", &ihdr);
    bloco_png(&mut png, b"IDAT", &zlib);
    bloco_png(&mut png, b"IEND", &[]);
    std::fs::write(caminho, png)
}

fn bloco_png(png: &mut Vec<u8>, nome: &[u8; 4], dados: &[u8]) {
    png.extend_from_slice(&(dados.len() as u32).to_be_bytes());
    png.extend_from_slice(nome);
    png.extend_from_slice(dados);
    let mut crc_dados = Vec::with_capacity(4 + dados.len());
    crc_dados.extend_from_slice(nome);
    crc_dados.extend_from_slice(dados);
    png.extend_from_slice(&crc32(&crc_dados).to_be_bytes());
}

fn crc32(dados: &[u8]) -> u32 {
    let mut crc: u32 = 0xFFFF_FFFF;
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
    !crc
}

fn adler32(dados: &[u8]) -> u32 {
    let (mut a, mut b) = (1u32, 0u32);
    for &byte in dados {
        a = (a + byte as u32) % 65521;
        b = (b + a) % 65521;
    }
    (b << 16) | a
}
