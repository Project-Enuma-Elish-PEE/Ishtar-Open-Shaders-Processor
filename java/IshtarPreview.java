import javax.imageio.ImageIO;
import javax.swing.*;
import javax.swing.border.EmptyBorder;
import javax.swing.event.DocumentEvent;
import javax.swing.event.DocumentListener;
import javax.swing.filechooser.FileNameExtensionFilter;
import javax.swing.table.DefaultTableModel;
import javax.swing.table.TableRowSorter;
import javax.swing.text.BadLocationException;
import java.awt.*;
import java.awt.datatransfer.DataFlavor;
import java.awt.event.KeyAdapter;
import java.awt.event.KeyEvent;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.WindowAdapter;
import java.awt.event.WindowEvent;
import java.awt.image.BufferedImage;
import java.io.BufferedReader;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Locale;
import java.util.Properties;
import java.util.concurrent.ThreadLocalRandom;
import java.util.concurrent.TimeUnit;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Ishtar Open Shaders-Processor: interface de gerador, no padrão do
 * launcher do Enki. A Ishtar é um gerador como o Enki, então a interface
 * é de gerador de verdade, não vitrine de amostra pronta: toolbar com
 * Gerar, configurações à esquerda com seções, abas Gerador, Amostras e
 * Avançado à direita, console embaixo com fonte ajustável, barra de
 * status com progresso, processo assíncrono com Parar, config
 * persistida em ishtar.properties, validações antes de gerar, preview
 * ao vivo ao mudar parâmetro e arrastar .png para dentro da janela.
 *
 *   javac -d out IshtarPreview.java
 *   java -cp out IshtarPreview [binario-ishtar] [pasta-de-saida]
 *   java -cp out IshtarPreview --headless [binario-ishtar] [pasta]
 */
public final class IshtarPreview extends JFrame {
    private static final String[] TIPOS_PADRAO = {"ceu", "agua", "iluminacao", "tipo"};
    private static final String[] GENEROS_PADRAO = {"sem-nuvem", "cirrus", "cirrocumulus",
        "cirrostratus", "altocumulus", "altostratus", "nimbostratus", "stratocumulus",
        "stratus", "cumulus", "cumulonimbus", "tempo"};
    private static final String[] PRESETS_TEMPO = {"manual", "convectivo",
        "tempestade", "frente", "cirrus", "limpo"};
    private static final String[] PRESETS_ASTRONOMIA = {"nenhuma",
        "noite-limpa", "dois-sois", "lua-cheia", "galaxia",
        "por-do-sol-lua"};
    private static final Path CONFIG = Path.of("ishtar.properties");

    // Perfil de hardware da interface, espelho do perfil do
    // binario Rust. Tela de 800x480, como a do EeePC 701, ou
    // ISHTAR_PERFIL=minimo ligam o caminho pequeno: janela que
    // cabe na tela, textura padrao menor, preview ao vivo
    // desligado e perfil repassado ao processo filho. Sem isso
    // vale o comportamento de sempre. A interface e opcional, a
    // CLI continua sendo o caminho CPU somente garantido.
    static boolean telaPequena() {
        String tela = System.getenv("ISHTAR_TELA");
        if (tela != null) {
            String[] partes = tela.toLowerCase(Locale.ROOT).split("x");
            if (partes.length == 2) {
                try {
                    return Integer.parseInt(partes[0].trim()) <= 800
                        && Integer.parseInt(partes[1].trim()) <= 480;
                } catch (NumberFormatException ignored) {
                    // segue para a tela real
                }
            }
        }
        try {
            Dimension scr = Toolkit.getDefaultToolkit().getScreenSize();
            return scr.width <= 800 && scr.height <= 480;
        } catch (RuntimeException e) {
            return false;
        }
    }

    static String perfilDeclarado() {
        String perfil = System.getenv("ISHTAR_PERFIL");
        if (perfil != null && !perfil.isBlank() && !"auto".equals(perfil)) {
            return perfil.trim();
        }
        return telaPequena() ? "minimo" : null;
    }

    static boolean perfilMinimo() {
        String perfil = perfilDeclarado();
        return "minimo".equals(perfil) || "eeepc".equals(perfil);
    }

    static int ladoPadrao() {
        String perfil = perfilDeclarado();
        if ("minimo".equals(perfil) || "eeepc".equals(perfil)) return 256;
        if ("baixo".equals(perfil)) return 384;
        return 512;
    }

    static int maxLargura() {
        String perfil = perfilDeclarado();
        if ("minimo".equals(perfil) || "eeepc".equals(perfil)) return 800;
        if ("baixo".equals(perfil)) return 1024;
        return 4096;
    }

    static int maxAltura() {
        String perfil = perfilDeclarado();
        if ("minimo".equals(perfil) || "eeepc".equals(perfil)) return 512;
        if ("baixo".equals(perfil)) return 1024;
        return 4096;
    }

    /** Comando do binario com o perfil inserido, se houver. */
    static List<String> comandoComPerfil(List<String> comando) {
        String perfil = perfilDeclarado();
        if (perfil == null || comando.contains("--perfil")) return comando;
        List<String> novo = new ArrayList<>(comando);
        novo.add(1, "--perfil");
        novo.add(2, perfil);
        return novo;
    }

    /** Processo filho com perfil e tela no ambiente, para o
     *  binario detectar o mesmo que a interface detectou. */
    static Process iniciarProcesso(List<String> comando) throws IOException {
        ProcessBuilder pb = new ProcessBuilder(comandoComPerfil(comando));
        String perfil = perfilDeclarado();
        if (perfil != null) pb.environment().put("ISHTAR_PERFIL", perfil);
        try {
            Dimension scr = Toolkit.getDefaultToolkit().getScreenSize();
            pb.environment().putIfAbsent("ISHTAR_TELA", scr.width + "x" + scr.height);
        } catch (RuntimeException ignored) {
            // sem tela, como no headless, o ambiente ja manda
        }
        return pb.redirectErrorStream(true).start();
    }

    /**
     * Estado da barra de progresso, puro e testavel sem janela.
     *
     * A causa do piscar relatado em 2026-12-29: o timer da agua
     * pedia preview a cada 180 ms e cada pedido ligava a barra
     * indeterminada com texto "preview...", cada DONE desligava,
     * punha 100 e texto com ms, e o pedido pendente religava tudo
     * no mesmo instante. A barra alternava varias vezes por segundo
     * sem acompanhar fluxo nenhum.
     *
     * Aqui a tarefa tem identidade: pedido substituido na mesma
     * tarefa nao reinicia valor nem texto, fracao so anda para
     * frente, pintura sai em lote no maximo a cada 100 ms e a
     * conclusao espera um periodo de graca. Se outro pedido da
     * mesma tarefa chega na graca, a conclusao cancela e a barra
     * segue como estava. So depois do silencio ela completa e
     * limpa. Memoria e cache sao rotulo separado e nao entram
     * neste estado, entao nao redesenham a barra.
     */
    static final class FluxoProgresso {
        record Estado(boolean visivel, int valor, boolean indeterminado, String texto) {}

        private String tarefa;
        private String rotulo = "";
        private String rotuloFinal = "";
        private boolean indeterminado;
        private int valor;
        private long concluirEm = -1;
        private long limparEm = -1;
        private long ultimaPintura = -10_000;
        private boolean sujo;
        private Estado pintado = new Estado(false, 0, false, "");
        int pinturas;

        void iniciar(long agora, String novaTarefa, String novoRotulo, boolean indet) {
            if (novaTarefa.equals(tarefa)) {
                // mesma tarefa, pedido substituido ou novo quadro do
                // preview continuo: cancela conclusao pendente e nao
                // reinicia valor, modo nem texto a toa
                concluirEm = -1;
                limparEm = -1;
                rotuloFinal = "";
                if (!novoRotulo.equals(rotulo)) { rotulo = novoRotulo; sujo = true; }
                return;
            }
            tarefa = novaTarefa;
            rotulo = novoRotulo;
            indeterminado = indet;
            valor = 0;
            concluirEm = -1;
            limparEm = -1;
            sujo = true;
        }

        void atualizar(long agora, String tarefaAlvo, double fracao, String novoRotulo) {
            if (!tarefaAlvo.equals(tarefa)) iniciar(agora, tarefaAlvo, novoRotulo, false);
            concluirEm = -1;
            limparEm = -1;
            int pct = (int) Math.round(Math.max(0.0, Math.min(1.0, fracao)) * 100);
            if (pct > valor) { valor = pct; sujo = true; }
            if (indeterminado) { indeterminado = false; sujo = true; }
            if (!novoRotulo.equals(rotulo)) { rotulo = novoRotulo; sujo = true; }
        }

        void concluir(long agora, String tarefaAlvo, String rotuloFinal, long gracaMs) {
            if (!tarefaAlvo.equals(tarefa)) return;
            // rotulo final so entra na transicao: durante a graca
            // o texto pintado nao alterna a cada quadro
            this.rotuloFinal = rotuloFinal;
            concluirEm = agora + gracaMs;
            limparEm = concluirEm + 800;
            sujo = true;
        }

        void falhar(long agora, String tarefaAlvo, String rotuloFinal) {
            if (!tarefaAlvo.equals(tarefa)) return;
            rotulo = rotuloFinal;
            indeterminado = false;
            concluirEm = agora;
            limparEm = agora + 1200;
            sujo = true;
        }

        void cancelar() {
            tarefa = null;
            rotulo = "";
            indeterminado = false;
            valor = 0;
            concluirEm = -1;
            limparEm = -1;
            sujo = true;
        }

        /** Estado para pintar agora, ou null se nada mudou ou se a
         *  taxa de pintura ainda nao liberou. Transicao final fura
         *  a taxa para a barra nao ficar atrasada no fim. */
        Estado tick(long agora) {
            boolean transicao = false;
            if (concluirEm >= 0 && agora >= concluirEm && valor < 100) {
                valor = 100;
                indeterminado = false;
                if (!rotuloFinal.isEmpty()) rotulo = rotuloFinal;
                transicao = true;
                sujo = true;
            }
            if (limparEm >= 0 && agora >= limparEm && tarefa != null) {
                tarefa = null;
                rotulo = "";
                valor = 0;
                indeterminado = false;
                concluirEm = -1;
                limparEm = -1;
                transicao = true;
                sujo = true;
            }
            if (!sujo) return null;
            if (!transicao && agora - ultimaPintura < 100) return null;
            Estado novo = tarefa == null
                ? new Estado(false, 0, false, "")
                : new Estado(true, valor, indeterminado,
                    indeterminado ? rotulo : valor + "% " + rotulo);
            sujo = false;
            if (novo.equals(pintado)) return null;
            pintado = novo;
            ultimaPintura = agora;
            pinturas++;
            return novo;
        }
    }

    private final Properties cfg = new Properties();
    private int logFont = 12;

    // ---- painel da esquerda ----
    private final JTextField binary = new JTextField(30);
    private final JTextField outDir = new JTextField("amostras", 30);
    private final JComboBox<String> tipo = new JComboBox<>(TIPOS_PADRAO);
    private final JLabel tipoDesc = new JLabel(" ");
    private final JComboBox<String> genero = new JComboBox<>(GENEROS_PADRAO);
    private final JLabel generoDesc = new JLabel(" ");
    private final JSpinner seed = spin(7L, 0L, 4_294_967_295L, 1L, "0");
    private final JButton rndSeed = new JButton("Aleatória");
    private final JSpinner width = spin(ladoPadrao(), 16, maxLargura(), 16, "0");
    private final JSpinner height = spin(ladoPadrao(), 16, maxAltura(), 16, "0");
    private final JSlider tempo = new JSlider(0, 600, 0);
    private final JLabel tempoValor = new JLabel("0.0s");
    private final JSlider solElev = new JSlider(-20, 160, 90);
    private final JLabel solElevValor = new JLabel("0.90");
    private final JSlider solAzim = new JSlider(0, 628, 70);
    private final JLabel solAzimValor = new JLabel("0.70");
    private final JCheckBox aoVivo = new JCheckBox(
        "Preview ao vivo ao mudar parâmetro", !perfilMinimo());
    private final JCheckBox animar = new JCheckBox("Animar tempo (água e nuvem)", false);
    private final JComboBox<String> presetTempo = new JComboBox<>(PRESETS_TEMPO);
    private final JSpinner tempAr = spin(30.0, -20.0, 45.0, 0.5, "0.0");
    private final JSpinner urBaixa = spin(0.65, 0.0, 1.0, 0.01, "0.00");
    private final JSpinner urMedia = spin(0.55, 0.0, 1.0, 0.01, "0.00");
    private final JSpinner urAlta = spin(0.75, 0.0, 1.0, 0.01, "0.00");
    private final JSpinner cape = spin(600.0, 0.0, 5000.0, 50.0, "0");
    private final JSpinner dtSim = spin(0.0, 0.0, 86400.0, 60.0, "0");
    private final JComboBox<String> presetAstronomia =
        new JComboBox<>(PRESETS_ASTRONOMIA);
    private final JLabel astronomiaDesc = new JLabel(" ");
    private final JCheckBox astroSobrescrever =
        new JCheckBox("Sobrescrever tempo e fase do preset", false);
    private final JSpinner astroT = spin(80.0, -10000.0, 10000.0, 1.0, "0.0");
    private final JSpinner astroFase = spin(0.0, -6.283, 6.283, 0.1, "0.00");
    // Editor de ceu completo, pedido de Mateus em 2026-12-29.
    private final JSpinner nSois = spin(2, 1, 4, 1, "0");
    private final JSpinner nLuas = spin(1, 0, 4, 1, "0");
    private final JSpinner ganhoGalaxia = spin(0.04, 0.0, 1.0, 0.01, "0.00");
    private final JSpinner ganhoNebulosa = spin(0.35, 0.0, 4.0, 0.05, "0.00");
    private final JSpinner ganhoEstrelas = spin(1.0, 0.0, 4.0, 0.05, "0.00");
    private final JSpinner ganhoLuar = spin(1.0, 0.0, 8.0, 0.1, "0.0");
    private final JSpinner exposicao = spin(1.0, 0.05, 20.0, 0.05, "0.00");
    private final JSpinner corForte = spin(1.0, 0.0, 1.0, 0.05, "0.00");

    // ---- ações e saída ----
    private final JButton gerar = new JButton("Gerar");
    private final JButton amostras = new JButton("Gerar amostras");
    private final JButton bench = new JButton("Bench");
    private final JButton stop = new JButton("Parar");
    private final JTextArea log = new JTextArea(
        telaPequena() ? 5 : 10, telaPequena() ? 48 : 80);
    private final JLabel status = new JLabel(" pronto");
    private final JProgressBar progressBar = new JProgressBar(0, 100);
    private final FluxoProgresso fluxoProgresso = new FluxoProgresso();
    private final Timer progressTimer = new Timer(100, e -> aplicarProgresso());
    private final java.util.concurrent.atomic.AtomicReference<String> progressLinhaPendente =
        new java.util.concurrent.atomic.AtomicReference<>();
    private final java.util.concurrent.atomic.AtomicBoolean progressAgendado =
        new java.util.concurrent.atomic.AtomicBoolean();
    private volatile Process processo;
    private volatile boolean rodando;

    // ---- gerador ----
    private final ImageView preview = new ImageView();
    private final JLabel previewSummary = new JLabel(" ");
    private Path ultimaGerada;
    private JFrame previewWindow;
    private final ImageView previewWindowView = new ImageView();

    // ---- amostras ----
    private final DefaultTableModel sampleModel = new DefaultTableModel(
        new Object[] {"Arquivo", "Tipo", "MB", "Data"}, 0) {
        @Override public boolean isCellEditable(int r, int c) { return false; }
    };
    private final JTable sampleTable = new JTable(sampleModel);
    private final TableRowSorter<DefaultTableModel> sampleSorter = new TableRowSorter<>(sampleModel);
    private final JTextField sampleFilter = new JTextField();
    private final JLabel sampleSummary = new JLabel(" ");
    private final List<Path> sampleFiles = new ArrayList<>();

    // ---- avançado ----
    private final DefaultTableModel paramModel = new DefaultTableModel(
        new Object[] {"Grupo", "Parâmetro", "Valor", "Padrão"}, 0) {
        @Override public boolean isCellEditable(int r, int c) { return c == 2; }
    };
    private final JTable paramTable = new JTable(paramModel);
    private final TableRowSorter<DefaultTableModel> paramSorter = new TableRowSorter<>(paramModel);
    private final JTextField paramFilter = new JTextField();
    private boolean paramsLoaded;

    private final Timer liveTimer = new Timer(500, e -> {
        if (aoVivo.isSelected() && !rodando) gerarAtual();
    });
    private final Timer animTimer = new Timer(900, e -> {
        if (!animar.isSelected() || rodando) return;
        int v = tempo.getValue() + 10;
        if (v > tempo.getMaximum()) v = 0;
        tempo.setValue(v);
    });

    private IshtarPreview(Path binario, Path saida) {
        super("Ishtar Open Shaders-Processor");
        loadConfig();
        binary.setText(cfg.getProperty("binary", binario.toString()));
        outDir.setText(saida != null ? saida.toString() : cfg.getProperty("outDir", "amostras"));
        tipo.setSelectedItem(cfg.getProperty("tipo", "agua"));
        genero.setSelectedItem(cfg.getProperty("genero", "cumulus"));
        seed.setValue(longCfg("seed", 7L));
        width.setValue(Math.max(16, Math.min(maxLargura(),
            (int) longCfg("width", ladoPadrao()))));
        height.setValue(Math.max(16, Math.min(maxAltura(),
            (int) longCfg("height", ladoPadrao()))));
        tempo.setValue((int) Math.round(doubleCfg("tempo", 0) * 10));
        solElev.setValue((int) Math.round(doubleCfg("solElev", 0.9) * 100));
        solAzim.setValue((int) Math.round(doubleCfg("solAzim", 0.7) * 100));
        aoVivo.setSelected(Boolean.parseBoolean(cfg.getProperty("aoVivo", "true")));
        presetTempo.setSelectedItem(cfg.getProperty("presetTempo", "manual"));
        tempAr.setValue(doubleCfg("tempAr", 30.0));
        urBaixa.setValue(doubleCfg("urBaixa", 0.65));
        urMedia.setValue(doubleCfg("urMedia", 0.55));
        urAlta.setValue(doubleCfg("urAlta", 0.75));
        cape.setValue(doubleCfg("cape", 600.0));
        dtSim.setValue(doubleCfg("dtSim", 0.0));
        presetAstronomia.setSelectedItem(cfg.getProperty("presetAstronomia", "nenhuma"));
        astroSobrescrever.setSelected(
            Boolean.parseBoolean(cfg.getProperty("astroSobrescrever", "false")));
        astroT.setValue(doubleCfg("astroT", 80.0));
        astroFase.setValue(doubleCfg("astroFase", 0.0));
        nSois.setValue((int) longCfg("nSois", 2));
        nLuas.setValue((int) longCfg("nLuas", 1));
        ganhoGalaxia.setValue(doubleCfg("ganhoGalaxia", 0.04));
        ganhoNebulosa.setValue(doubleCfg("ganhoNebulosa", 0.35));
        ganhoEstrelas.setValue(doubleCfg("ganhoEstrelas", 1.0));
        ganhoLuar.setValue(doubleCfg("ganhoLuar", 1.0));
        exposicao.setValue(doubleCfg("exposicao", 1.0));
        corForte.setValue(doubleCfg("corForte", 1.0));
        logFont = (int) longCfg("logFont", 12);

        setDefaultCloseOperation(EXIT_ON_CLOSE);
        addWindowListener(new WindowAdapter() {
            @Override public void windowClosing(WindowEvent e) {
                collect();
                cfg.setProperty("winW", String.valueOf(getWidth()));
                cfg.setProperty("winH", String.valueOf(getHeight()));
                saveConfig();
                stopProcess();
            }
        });
        log.setEditable(false);
        log.setFont(new Font(Font.MONOSPACED, Font.PLAIN, logFont));
        liveTimer.setRepeats(false);
        progressTimer.setRepeats(true);
        progressTimer.start();
        syncSliderLabels();
        syncTipoMode();

        JTabbedPane tabs = new JTabbedPane();
        tabs.addTab("Gerador", generatorTab());
        tabs.addTab("Amostras", samplesTab());
        tabs.addTab("Avançado", advancedTab());
        tabs.addChangeListener(e -> {
            String t = tabs.getTitleAt(tabs.getSelectedIndex());
            if ("Avançado".equals(t)) loadParams(false);
            if ("Amostras".equals(t)) refreshSamples();
        });

        JSplitPane lower = new JSplitPane(JSplitPane.VERTICAL_SPLIT, tabs, consolePanel());
        lower.setResizeWeight(0.62);
        lower.setResizeWeight(0.72);
        JSplitPane main = new JSplitPane(JSplitPane.HORIZONTAL_SPLIT, settingsScroll(), lower);
        main.setResizeWeight(0.30);
        main.setDividerLocation(telaPequena() ? 300 : 470);

        setLayout(new BorderLayout());
        add(toolbar(), BorderLayout.NORTH);
        add(main, BorderLayout.CENTER);
        add(statusBar(), BorderLayout.SOUTH);
        dropFiles(getRootPane());
        wireLive();
        setRunning(false);
        refreshSamples();
        Dimension scr = Toolkit.getDefaultToolkit().getScreenSize();
        int w = (int) longCfg("winW", telaPequena() ? scr.width : 1280);
        int h = (int) longCfg("winH", telaPequena() ? scr.height : 840);
        // Janela nunca maior que a tela: em 800x480 o minimo
        // antigo de 900x600 nascia cortado.
        setSize(Math.min(scr.width, Math.max(640, w)),
                Math.min(scr.height, Math.max(420, h)));
        setLocationRelativeTo(null);
        append("Ishtar pronta. Gerar calcula a textura no Fortran e mostra o preview.");
        SwingUtilities.invokeLater(this::loadTipos);
        SwingUtilities.invokeLater(this::loadGeneros);
    }

    // ================================================================ config
    private void loadConfig() {
        try (InputStream in = Files.newInputStream(CONFIG)) {
            cfg.load(in);
        } catch (IOException ignored) {
            // primeira execução: padrões
        }
    }

    private void saveConfig() {
        try (OutputStream out = Files.newOutputStream(CONFIG)) {
            cfg.store(out, "Ishtar Open Shaders-Processor");
        } catch (IOException ignored) {
            // sem permissão de escrita: segue em memória, como no Enki
        }
    }

    private long longCfg(String k, long d) {
        try { return Long.parseLong(cfg.getProperty(k)); } catch (RuntimeException e) { return d; }
    }

    private double doubleCfg(String k, double d) {
        try { return Double.parseDouble(cfg.getProperty(k)); } catch (RuntimeException e) { return d; }
    }

    private void collect() {
        cfg.setProperty("binary", binary.getText().trim());
        cfg.setProperty("outDir", outDir.getText().trim().isEmpty() ? "amostras" : outDir.getText().trim());
        Object t = tipo.getSelectedItem();
        cfg.setProperty("tipo", t == null ? "agua" : t.toString());
        Object g = genero.getSelectedItem();
        cfg.setProperty("genero", g == null ? "cumulus" : g.toString());
        cfg.setProperty("seed", String.valueOf(num(seed).longValue()));
        cfg.setProperty("width", String.valueOf(num(width).intValue()));
        cfg.setProperty("height", String.valueOf(num(height).intValue()));
        cfg.setProperty("tempo", String.valueOf(tempo.getValue() / 10.0));
        cfg.setProperty("solElev", String.valueOf(solElev.getValue() / 100.0));
        cfg.setProperty("solAzim", String.valueOf(solAzim.getValue() / 100.0));
        cfg.setProperty("aoVivo", String.valueOf(aoVivo.isSelected()));
        cfg.setProperty("presetTempo", String.valueOf(presetTempo.getSelectedItem()));
        cfg.setProperty("tempAr", String.valueOf(num(tempAr).doubleValue()));
        cfg.setProperty("urBaixa", String.valueOf(num(urBaixa).doubleValue()));
        cfg.setProperty("urMedia", String.valueOf(num(urMedia).doubleValue()));
        cfg.setProperty("urAlta", String.valueOf(num(urAlta).doubleValue()));
        cfg.setProperty("cape", String.valueOf(num(cape).doubleValue()));
        cfg.setProperty("dtSim", String.valueOf(num(dtSim).doubleValue()));
        cfg.setProperty("presetAstronomia",
            String.valueOf(presetAstronomia.getSelectedItem()));
        cfg.setProperty("astroSobrescrever",
            String.valueOf(astroSobrescrever.isSelected()));
        cfg.setProperty("astroT", String.valueOf(num(astroT).doubleValue()));
        cfg.setProperty("astroFase", String.valueOf(num(astroFase).doubleValue()));
        cfg.setProperty("nSois", String.valueOf(num(nSois).intValue()));
        cfg.setProperty("nLuas", String.valueOf(num(nLuas).intValue()));
        cfg.setProperty("ganhoGalaxia", String.valueOf(num(ganhoGalaxia).doubleValue()));
        cfg.setProperty("ganhoNebulosa", String.valueOf(num(ganhoNebulosa).doubleValue()));
        cfg.setProperty("ganhoEstrelas", String.valueOf(num(ganhoEstrelas).doubleValue()));
        cfg.setProperty("ganhoLuar", String.valueOf(num(ganhoLuar).doubleValue()));
        cfg.setProperty("exposicao", String.valueOf(num(exposicao).doubleValue()));
        cfg.setProperty("corForte", String.valueOf(num(corForte).doubleValue()));
        cfg.setProperty("logFont", String.valueOf(logFont));
    }

    // ================================================================ barras
    private JToolBar toolbar() {
        gerar.addActionListener(e -> gerarAtual());
        gerar.setMnemonic(java.awt.event.KeyEvent.VK_G);
        gerar.setToolTipText("Gerar a textura com os parâmetros atuais e mostrar o preview");
        amostras.addActionListener(e -> startEngine(
            List.of(binary.getText().trim(), "amostras", outPath().toString()), "amostras",
            this::refreshSamples));
        amostras.setToolTipText("Gerar as amostras padrão e os 10 gêneros de nuvem na pasta de saída");
        bench.addActionListener(e -> startEngine(
            List.of(binary.getText().trim(), "bench"), "bench", null));
        bench.setToolTipText("Medir os quatro geradores em 256, 512 e 1024");
        stop.addActionListener(e -> stopProcess());
        stop.setMnemonic(java.awt.event.KeyEvent.VK_P);
        stop.setToolTipText("Encerrar o processo do gerador");
        JButton save = new JButton("Salvar config");
        save.addActionListener(e -> {
            collect();
            saveConfig();
            append("configurações salvas em ishtar.properties");
        });
        JToolBar tb = new JToolBar();
        tb.setFloatable(false);
        tb.setBorder(new EmptyBorder(6, 8, 6, 8));
        tb.add(gerar);
        tb.addSeparator(new Dimension(8, 0));
        tb.add(amostras);
        tb.add(bench);
        tb.addSeparator(new Dimension(8, 0));
        tb.add(stop);
        tb.add(Box.createHorizontalGlue());
        tb.add(save);
        return tb;
    }

    private JPanel statusBar() {
        progressBar.setStringPainted(true);
        progressBar.setPreferredSize(new Dimension(360, 20));
        progressBar.setString("");
        JPanel p = new JPanel(new BorderLayout(8, 0));
        p.setBorder(new EmptyBorder(2, 8, 2, 8));
        p.add(status, BorderLayout.WEST);
        p.add(progressBar, BorderLayout.EAST);
        return p;
    }

    private static long agoraMs() { return System.currentTimeMillis(); }

    private void aplicarProgresso() {
        FluxoProgresso.Estado e = fluxoProgresso.tick(agoraMs());
        if (e == null) return;
        if (progressBar.isIndeterminate() != e.indeterminado()) {
            progressBar.setIndeterminate(e.indeterminado());
        }
        if (progressBar.getValue() != e.valor()) progressBar.setValue(e.valor());
        if (!e.texto().equals(progressBar.getString())) progressBar.setString(e.texto());
    }

    private void filaProgresso(String line) {
        progressLinhaPendente.set(line);
        if (progressAgendado.compareAndSet(false, true)) {
            SwingUtilities.invokeLater(() -> {
                progressAgendado.set(false);
                String pendente = progressLinhaPendente.getAndSet(null);
                if (pendente != null) showProgress(pendente);
            });
        }
    }

    private void showProgress(String line) {
        String[] f = line.trim().split("\\s+", 3);
        try {
            double fracao = Double.parseDouble(f[1]);
            String stage = f.length > 2 ? f[2] : "";
            fluxoProgresso.atualizar(agoraMs(), "motor", fracao, stage);
            aplicarProgresso();
        } catch (RuntimeException ignored) {
            // linha malformada: ignora
        }
    }

    private JPanel consolePanel() {
        JButton clear = new JButton("Limpar");
        clear.addActionListener(e -> log.setText(""));
        JButton bigger = new JButton("A+");
        JButton smaller = new JButton("A-");
        bigger.addActionListener(e -> setLogFont(logFont + 1));
        smaller.addActionListener(e -> setLogFont(logFont - 1));
        JPanel bar = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 2));
        bar.add(new JLabel("Saída do gerador"));
        bar.add(Box.createHorizontalStrut(8));
        bar.add(smaller);
        bar.add(bigger);
        bar.add(clear);
        JPanel p = new JPanel(new BorderLayout());
        p.add(bar, BorderLayout.NORTH);
        p.add(new JScrollPane(log), BorderLayout.CENTER);
        return p;
    }

    private void setLogFont(int px) {
        logFont = Math.max(8, Math.min(28, px));
        log.setFont(new Font(Font.MONOSPACED, Font.PLAIN, logFont));
        log.repaint();
    }

    private void append(String linha) {
        log.append(linha + "\n");
        if (log.getDocument().getLength() > 200_000) {
            try {
                log.getDocument().remove(0, 100_000);
            } catch (BadLocationException ignored) {
                // nada a fazer
            }
        }
        log.setCaretPosition(log.getDocument().getLength());
    }

    // ================================================================ painéis
    private JScrollPane settingsScroll() {
        JPanel p = new JPanel(new GridBagLayout());
        p.setBorder(new EmptyBorder(8, 8, 8, 8));
        tipoDesc.setPreferredSize(new Dimension(230, 28));
        generoDesc.setPreferredSize(new Dimension(230, 28));
        astronomiaDesc.setPreferredSize(new Dimension(230, 28));
        int y = 0;
        y = section(p, "Gerador", y);
        y = row(p, "Tipo", tipo, y);
        y = row(p, "", tipoDesc, y);
        y = row(p, "Seed", seedRow(), y);
        y = row(p, "Tamanho (largura x altura)", sizeRow(), y);
        y = section(p, "Água", y);
        y = row(p, "Tempo (s)", sliderRow(tempo, tempoValor), y);
        y = row(p, "", animar, y);
        y = section(p, "Sol", y);
        y = row(p, "Elevação (rad)", sliderRow(solElev, solElevValor), y);
        y = row(p, "Azimute (rad)", sliderRow(solAzim, solAzimValor), y);
        y = section(p, "Céu", y);
        y = row(p, "Gênero de nuvem", genero, y);
        y = row(p, "", generoDesc, y);
        y = section(p, "Tempo atmosférico (nuvens candidatas)", y);
        y = row(p, "Preset de tempo", presetTempo, y);
        y = row(p, "Temperatura do ar (°C)", tempAr, y);
        y = row(p, "Umidade baixa", urBaixa, y);
        y = row(p, "Umidade média", urMedia, y);
        y = row(p, "Umidade alta", urAlta, y);
        y = row(p, "CAPE (J/kg)", cape, y);
        y = row(p, "Avançar tempo simulado (s)", dtSim, y);
        y = section(p, "Astronomia (efeméride de Kepler)", y);
        y = row(p, "Preset de astronomia", presetAstronomia, y);
        y = row(p, "", astronomiaDesc, y);
        y = row(p, "", astroSobrescrever, y);
        y = row(p, "Tempo (dias)", astroT, y);
        y = row(p, "Fase de rotação (rad)", astroFase, y);
        y = section(p, "Editor de céu", y);
        y = row(p, "Quantidade de sóis", nSois, y);
        y = row(p, "Quantidade de luas", nLuas, y);
        y = row(p, "Intensidade da galáxia", ganhoGalaxia, y);
        y = row(p, "Intensidade da nebulosa", ganhoNebulosa, y);
        y = row(p, "Intensidade das estrelas", ganhoEstrelas, y);
        y = row(p, "Intensidade do luar", ganhoLuar, y);
        y = row(p, "Exposição", exposicao, y);
        y = row(p, "Cor forte artística", corForte, y);
        y = section(p, "Preview", y);
        y = row(p, "", aoVivo, y);
        y = section(p, "Saída", y);
        y = row(p, "Pasta de saída", outDirRow(), y);
        y = section(p, "Motor", y);
        y = row(p, "Executável ishtar", binaryRow(), y);
        GridBagConstraints c = new GridBagConstraints();
        c.gridx = 0;
        c.gridy = y;
        c.weighty = 1;
        p.add(Box.createVerticalGlue(), c);
        p.setPreferredSize(new Dimension(430, p.getPreferredSize().height));
        JScrollPane sc = new JScrollPane(p);
        sc.setBorder(BorderFactory.createTitledBorder("Configurações"));
        sc.getVerticalScrollBar().setUnitIncrement(18);
        sc.setHorizontalScrollBarPolicy(ScrollPaneConstants.HORIZONTAL_SCROLLBAR_NEVER);
        return sc;
    }

    private JPanel seedRow() {
        rndSeed.setToolTipText("Sortear uma seed nova");
        rndSeed.addActionListener(e -> seed.setValue(
            ThreadLocalRandom.current().nextLong(0L, 4_294_967_296L)));
        JPanel p = new JPanel(new BorderLayout(6, 0));
        p.add(seed, BorderLayout.CENTER);
        p.add(rndSeed, BorderLayout.EAST);
        return p;
    }

    private JPanel sizeRow() {
        JPanel p = new JPanel(new FlowLayout(FlowLayout.LEFT, 4, 0));
        width.setPreferredSize(new Dimension(105, 26));
        height.setPreferredSize(new Dimension(105, 26));
        p.add(width);
        p.add(new JLabel("x"));
        p.add(height);
        return p;
    }

    private JPanel sliderRow(JSlider slider, JLabel valor) {
        JPanel p = new JPanel(new BorderLayout(6, 0));
        p.add(slider, BorderLayout.CENTER);
        p.add(valor, BorderLayout.EAST);
        return p;
    }

    private JPanel outDirRow() {
        JButton pick = new JButton("...");
        pick.setToolTipText("Escolher a pasta onde as texturas geradas são gravadas");
        pick.addActionListener(e -> {
            JFileChooser fc = new JFileChooser(Path.of(".").toFile());
            fc.setFileSelectionMode(JFileChooser.DIRECTORIES_ONLY);
            if (fc.showOpenDialog(this) == JFileChooser.APPROVE_OPTION) {
                outDir.setText(fc.getSelectedFile().getAbsolutePath());
                refreshSamples();
            }
        });
        JPanel p = new JPanel(new BorderLayout(6, 0));
        p.add(outDir, BorderLayout.CENTER);
        p.add(pick, BorderLayout.EAST);
        return p;
    }

    private JPanel binaryRow() {
        JButton pick = new JButton("...");
        pick.setToolTipText("Escolher o executável ishtar compilado");
        pick.addActionListener(e -> {
            JFileChooser fc = new JFileChooser(Path.of(".").toFile());
            if (fc.showOpenDialog(this) == JFileChooser.APPROVE_OPTION) {
                binary.setText(fc.getSelectedFile().getAbsolutePath());
            }
        });
        JPanel p = new JPanel(new BorderLayout(6, 0));
        p.add(binary, BorderLayout.CENTER);
        p.add(pick, BorderLayout.EAST);
        return p;
    }

    private JPanel generatorTab() {
        JButton open = new JButton("Abrir...");
        open.setToolTipText("Abrir uma textura .png de fora");
        open.addActionListener(e -> openImageFile());
        JButton detach = new JButton("Janela");
        detach.setToolTipText("Abrir o preview numa janela separada (redimensionável)");
        detach.addActionListener(e -> togglePreviewWindow());
        JButton savePng = new JButton("Salvar PNG...");
        savePng.setToolTipText("Copiar a textura atual para um arquivo escolhido");
        savePng.addActionListener(e -> saveCopy());
        JButton zoomFit = new JButton("Ajustar");
        zoomFit.addActionListener(e -> preview.setZoom(0));
        JButton zoom100 = new JButton("100%");
        zoom100.addActionListener(e -> preview.setZoom(1.0));
        JPanel bar = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 2));
        bar.add(open);
        bar.add(detach);
        bar.add(savePng);
        bar.add(zoomFit);
        bar.add(zoom100);
        JPanel p = new JPanel(new BorderLayout());
        p.add(bar, BorderLayout.NORTH);
        p.add(preview, BorderLayout.CENTER);
        JPanel foot = new JPanel(new BorderLayout());
        JLabel hint = new JLabel("  (arraste um .png para cá; roda do mouse dá zoom no preview)");
        hint.setForeground(Color.GRAY);
        previewSummary.setForeground(Color.GRAY);
        previewSummary.setBorder(new EmptyBorder(0, 6, 0, 6));
        foot.add(hint, BorderLayout.WEST);
        foot.add(previewSummary, BorderLayout.EAST);
        p.add(foot, BorderLayout.SOUTH);
        return p;
    }

    private JPanel samplesTab() {
        sampleTable.setRowSorter(sampleSorter);
        sampleTable.setFillsViewportHeight(true);
        sampleTable.setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION);
        sampleSorter.setSortKeys(List.of(new RowSorter.SortKey(3, SortOrder.DESCENDING)));
        sampleTable.getSelectionModel().addListSelectionListener(e -> {
            if (e.getValueIsAdjusting()) return;
            int r = sampleTable.getSelectedRow();
            if (r >= 0 && r < sampleFiles.size()) {
                int model = sampleTable.convertRowIndexToModel(r);
                showImage(sampleFiles.get(model));
            }
        });
        sampleTable.addMouseListener(new MouseAdapter() {
            @Override public void mouseClicked(MouseEvent e) {
                if (e.getClickCount() == 2) useSelectedSample();
            }
        });
        sampleTable.addKeyListener(new KeyAdapter() {
            @Override public void keyPressed(KeyEvent e) {
                if (e.getKeyCode() == KeyEvent.VK_ENTER) useSelectedSample();
                if (e.getKeyCode() == KeyEvent.VK_DELETE) deleteSelectedSamples();
            }
        });
        sampleFilter.setToolTipText("Filtra por arquivo ou tipo");
        sampleFilter.getDocument().addDocumentListener(new DocumentListener() {
            private void apply() {
                String q = sampleFilter.getText().trim();
                sampleSorter.setRowFilter(q.isEmpty() ? null
                    : RowFilter.regexFilter("(?i)" + Pattern.quote(q)));
            }
            @Override public void insertUpdate(DocumentEvent e) { apply(); }
            @Override public void removeUpdate(DocumentEvent e) { apply(); }
            @Override public void changedUpdate(DocumentEvent e) { apply(); }
        });
        JButton reload = new JButton("Recarregar");
        reload.addActionListener(e -> refreshSamples());
        JButton use = new JButton("Usar selecionado");
        use.setToolTipText("Carregar os parâmetros pelo nome do arquivo e gerar de novo");
        use.addActionListener(e -> useSelectedSample());
        JButton delete = new JButton("Apagar");
        delete.setToolTipText("Apagar as amostras selecionadas");
        delete.addActionListener(e -> deleteSelectedSamples());
        JButton prune = new JButton("Limpar antigos...");
        prune.setToolTipText("Manter só as N amostras mais novas");
        prune.addActionListener(e -> pruneSamples());
        JPanel bar = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 2));
        bar.add(new JLabel("Filtrar:"));
        sampleFilter.setColumns(12);
        bar.add(sampleFilter);
        bar.add(reload);
        bar.add(use);
        bar.add(delete);
        bar.add(prune);
        JPanel p = new JPanel(new BorderLayout());
        p.add(bar, BorderLayout.NORTH);
        p.add(new JScrollPane(sampleTable), BorderLayout.CENTER);
        sampleSummary.setForeground(Color.GRAY);
        sampleSummary.setBorder(new EmptyBorder(4, 8, 4, 8));
        p.add(sampleSummary, BorderLayout.SOUTH);
        return p;
    }

    private JPanel advancedTab() {
        paramTable.setRowSorter(paramSorter);
        paramTable.setFillsViewportHeight(true);
        paramTable.getColumnModel().getColumn(2).setPreferredWidth(140);
        paramFilter.setToolTipText("Filtra por grupo ou nome");
        paramFilter.getDocument().addDocumentListener(new DocumentListener() {
            private void apply() {
                String q = paramFilter.getText().trim();
                paramSorter.setRowFilter(q.isEmpty() ? null
                    : RowFilter.regexFilter("(?i)" + Pattern.quote(q)));
            }
            @Override public void insertUpdate(DocumentEvent e) { apply(); }
            @Override public void removeUpdate(DocumentEvent e) { apply(); }
            @Override public void changedUpdate(DocumentEvent e) { apply(); }
        });
        JButton reload = new JButton("Recarregar do motor");
        reload.addActionListener(e -> loadParams(true));
        JButton apply = new JButton("Aplicar aos controles");
        apply.setToolTipText("Passar os valores da tabela para os controles da esquerda");
        apply.addActionListener(e -> applyParams());
        JButton reset = new JButton("Restaurar padrões");
        reset.addActionListener(e -> {
            for (int r = 0; r < paramModel.getRowCount(); r++) {
                paramModel.setValueAt(paramModel.getValueAt(r, 3), r, 2);
            }
            applyParams();
        });
        JPanel bar = new JPanel(new FlowLayout(FlowLayout.LEFT, 6, 2));
        bar.add(new JLabel("Filtrar:"));
        paramFilter.setColumns(18);
        bar.add(paramFilter);
        bar.add(reload);
        bar.add(apply);
        bar.add(reset);
        JPanel p = new JPanel(new BorderLayout());
        p.add(bar, BorderLayout.NORTH);
        p.add(new JScrollPane(paramTable), BorderLayout.CENTER);
        JLabel hint = new JLabel("  (a lista vem do próprio gerador, comando params)");
        hint.setForeground(Color.GRAY);
        p.add(hint, BorderLayout.SOUTH);
        return p;
    }

    // ================================================================ amostras
    private Path outPath() {
        String t = outDir.getText().trim();
        return Path.of(t.isEmpty() ? "amostras" : t);
    }

    private void refreshSamples() {
        sampleModel.setRowCount(0);
        sampleFiles.clear();
        long bytes = 0;
        Path dir = outPath();
        if (Files.isDirectory(dir)) {
            try (Stream<Path> st = Files.list(dir)) {
                List<Path> files = st
                    .filter(f -> f.getFileName().toString().toLowerCase(Locale.ROOT).endsWith(".png"))
                    .sorted(Comparator.comparing(f -> f.getFileName().toString()))
                    .toList();
                for (Path f : files) {
                    sampleFiles.add(f);
                    long size = Files.size(f);
                    bytes += size;
                    String nome = f.getFileName().toString();
                    String tipoNome = nome.replace(".png", "").split("-")[0];
                    sampleModel.addRow(new Object[] {nome, tipoNome,
                        String.format(Locale.ROOT, "%.2f", size / 1048576.0),
                        Files.getLastModifiedTime(f).toString().replace('T', ' ').substring(0, 16)});
                }
            } catch (IOException e) {
                append("não consegui listar " + dir + ": " + e.getMessage());
            }
        }
        sampleSummary.setText(sampleFiles.size() + " amostra(s) em " + dir + ", "
            + String.format(Locale.ROOT, "%.2f", bytes / 1048576.0) + " MB no total");
    }

    private List<Path> selectedSamples() {
        List<Path> sel = new ArrayList<>();
        for (int r : sampleTable.getSelectedRows()) {
            int model = sampleTable.convertRowIndexToModel(r);
            if (model >= 0 && model < sampleFiles.size()) sel.add(sampleFiles.get(model));
        }
        return sel;
    }

    private void useSelectedSample() {
        List<Path> sel = selectedSamples();
        if (sel.isEmpty()) return;
        Path f = sel.get(0);
        String nome = f.getFileName().toString().replace(".png", "");
        for (String t : TIPOS_PADRAO) {
            if (nome.startsWith(t)) {
                tipo.setSelectedItem(t);
                break;
            }
        }
        showImage(f);
        append("amostra escolhida: " + f.getFileName());
        gerarAtual();
    }

    private void deleteSelectedSamples() {
        List<Path> sel = selectedSamples();
        if (sel.isEmpty()) return;
        int ok = JOptionPane.showConfirmDialog(this,
            "Apagar " + sel.size() + " amostra(s)? Elas podem ser geradas de novo.",
            "Apagar", JOptionPane.OK_CANCEL_OPTION);
        if (ok != JOptionPane.OK_OPTION) return;
        for (Path f : sel) {
            try {
                Files.deleteIfExists(f);
                append("apagada: " + f.getFileName());
            } catch (IOException e) {
                append("não consegui apagar " + f.getFileName() + ": " + e.getMessage());
            }
        }
        refreshSamples();
    }

    private void pruneSamples() {
        if (sampleFiles.isEmpty()) return;
        String v = JOptionPane.showInputDialog(this,
            "Manter só as quantas amostras mais novas?", "Limpar antigos",
            JOptionPane.QUESTION_MESSAGE);
        if (v == null) return;
        int keep;
        try {
            keep = Integer.parseInt(v.trim());
        } catch (NumberFormatException e) {
            append("número inválido: " + v);
            return;
        }
        if (keep < 0 || keep >= sampleFiles.size()) {
            append("nada para limpar: " + sampleFiles.size() + " amostra(s), manter " + keep);
            return;
        }
        List<Path> ordenadas = new ArrayList<>(sampleFiles);
        ordenadas.sort(Comparator.comparing(f -> {
            try { return Files.getLastModifiedTime(f); }
            catch (IOException e) { return java.nio.file.attribute.FileTime.fromMillis(0); }
        }));
        List<Path> apagar = ordenadas.subList(0, ordenadas.size() - keep);
        int ok = JOptionPane.showConfirmDialog(this,
            "Apagar " + apagar.size() + " amostra(s) antiga(s)?",
            "Confirmar", JOptionPane.OK_CANCEL_OPTION);
        if (ok != JOptionPane.OK_OPTION) return;
        for (Path f : apagar) {
            try {
                Files.deleteIfExists(f);
            } catch (IOException e) {
                append("não consegui apagar " + f.getFileName() + ": " + e.getMessage());
            }
        }
        refreshSamples();
    }

    // ================================================================ validação
    private boolean validateBinary() {
        String b = binary.getText().trim();
        if (b.isEmpty()) {
            append("erro: campo Executável ishtar vazio. Confira o campo \"Executável ishtar\".");
            status.setText(" executável não configurado");
            return false;
        }
        Path f = Path.of(b);
        if (f.getParent() != null && !Files.isRegularFile(f)) {
            append("erro: executável não encontrado: " + b);
            append("Confira o campo \"Executável ishtar\" (compile com ./run.sh).");
            status.setText(" executável não encontrado");
            return false;
        }
        return true;
    }

    /** Campos que o tipo escolhido não usa ficam desabilitados, como a forma no Enki. */
    private void syncTipoMode() {
        String t = String.valueOf(tipo.getSelectedItem());
        boolean agua = "agua".equals(t);
        boolean ceu = "ceu".equals(t);
        boolean sol = ceu || "iluminacao".equals(t);
        tempo.setEnabled(agua || ceu);
        animar.setEnabled(agua || ceu);
        genero.setEnabled(ceu);
        generoDesc.setEnabled(ceu);
        for (JComponent c : new JComponent[]{presetTempo,tempAr,urBaixa,urMedia,urAlta,cape,dtSim,nSois,nLuas,ganhoGalaxia,ganhoNebulosa,ganhoEstrelas,ganhoLuar,exposicao,corForte}) c.setEnabled(ceu);
        boolean astro = ceu
            && !"nenhuma".equals(String.valueOf(presetAstronomia.getSelectedItem()));
        presetAstronomia.setEnabled(ceu);
        astronomiaDesc.setEnabled(ceu);
        astroSobrescrever.setEnabled(astro);
        astroT.setEnabled(astro && astroSobrescrever.isSelected());
        astroFase.setEnabled(astro && astroSobrescrever.isSelected());
        solElev.setEnabled(sol && !astro);
        solAzim.setEnabled(sol && !astro);
        astronomiaDesc.setText("<html>" + switch (
                String.valueOf(presetAstronomia.getSelectedItem())) {
            case "noite-limpa" -> "estrelas, galáxia fraca e lua";
            case "dois-sois" -> "par apertado em órbita de Kepler";
            case "lua-cheia" -> "esfera iluminada oposta ao sol";
            case "galaxia" -> "faixa, nebulosas e estrelas fortes";
            case "por-do-sol-lua" -> "sol no horizonte e lua subindo";
            default -> "um sol pela elevação e azimute";
        } + "</html>");
        astronomiaDesc.setForeground(Color.GRAY);
        tipoDesc.setText("<html>" + switch (t) {
            case "ceu" -> "atmosfera esférica, ozônio, nuvem volumétrica";
            case "agua" -> "ondas com dispersão, Fresnel, especular GGX";
            case "iluminacao" -> "tipo com BRDF difusa de Lambert";
            default -> "classificação procedural de bioma";
        } + "</html>");
        tipoDesc.setForeground(Color.GRAY);
        String g = String.valueOf(genero.getSelectedItem());
        generoDesc.setText("<html>" + switch (g) {
            case "sem-nuvem" -> "só a atmosfera, sem nuvem";
            case "cirrus" -> "8 a 9 km, fino e fibroso";
            case "cirrocumulus" -> "7 a 7,3 km, grãos altos";
            case "cirrostratus" -> "7 a 9 km, véu alto";
            case "altocumulus" -> "4 a 4,4 km, carneirinhos";
            case "altostratus" -> "3 a 5 km, camada média";
            case "nimbostratus" -> "1 a 4 km, chuva contínua";
            case "stratocumulus" -> "1 a 1,5 km, rolos baixos";
            case "stratus" -> "0,3 a 0,7 km, nevoeiro em camada";
            case "cumulonimbus" -> "1 a 12 km, torre de tempestade";
            default -> "1 a 2,5 km, nuvens de bom tempo";
        } + "</html>");
        generoDesc.setForeground(Color.GRAY);
    }

    private void syncSliderLabels() {
        tempoValor.setText(String.format(Locale.ROOT, "%.1fs", tempo.getValue() / 10.0));
        solElevValor.setText(String.format(Locale.ROOT, "%.2f", solElev.getValue() / 100.0));
        solAzimValor.setText(String.format(Locale.ROOT, "%.2f", solAzim.getValue() / 100.0));
    }

    // ================================================================ motor assíncrono
    private void setRunning(boolean r) {
        rodando = r;
        gerar.setEnabled(!r);
        amostras.setEnabled(!r);
        bench.setEnabled(!r);
        stop.setEnabled(r);
        status.setText(r ? " gerando..." : " pronto");
    }

    private void stopProcess() {
        Process p = processo;
        if (p != null && p.isAlive()) {
            p.destroy();
            append("processo encerrado pelo botão Parar");
        }
        fluxoProgresso.cancelar();
        aplicarProgresso();
    }

    private void startEngine(List<String> comando, String rotulo, Runnable aoTerminar) {
        if (rodando) {
            append("já tem processo rodando, pare antes de começar outro");
            return;
        }
        if (!validateBinary()) return;
        collect();
        saveConfig();
        setRunning(true);
        fluxoProgresso.iniciar(agoraMs(), "motor", rotulo, true);
        aplicarProgresso();
        append("$ " + String.join(" ", comando));
        Thread t = new Thread(() -> {
            int codigo = -1;
            try {
                Process p = iniciarProcesso(comando);
                processo = p;
                try (BufferedReader r = new BufferedReader(
                        new InputStreamReader(p.getInputStream(), StandardCharsets.UTF_8))) {
                    String linha;
                    while ((linha = r.readLine()) != null) {
                        String l = linha;
                        if (l.startsWith("PROGRESS ")) filaProgresso(l);
                        else SwingUtilities.invokeLater(() -> append(l));
                    }
                }
                codigo = p.waitFor();
            } catch (IOException e) {
                SwingUtilities.invokeLater(() -> {
                    append("erro ao iniciar: " + e.getMessage());
                    append("Confira o campo \"Executável ishtar\" (o binário compilado).");
                });
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
            int cod = codigo;
            SwingUtilities.invokeLater(() -> {
                processo = null;
                setRunning(false);
                // graca maior que o timer de animacao: quadro
                // seguinte cancela a conclusao sem piscar
                if (cod == 0) fluxoProgresso.concluir(agoraMs(), "motor",
                    rotulo + " pronto", animar.isSelected() ? 1100 : 0);
                else fluxoProgresso.falhar(agoraMs(), "motor", rotulo + " falhou");
                aplicarProgresso();
                append(rotulo + " terminou com código " + cod);
                if (cod == 0 && aoTerminar != null) aoTerminar.run();
            });
        }, "ishtar-motor");
        t.setDaemon(true);
        t.start();
    }

    private void gerarAtual() {
        if (!validateBinary()) return;
        String t = String.valueOf(tipo.getSelectedItem());
        String g = String.valueOf(genero.getSelectedItem());
        String astro = String.valueOf(presetAstronomia.getSelectedItem());
        boolean comAstro = "ceu".equals(t) && !"nenhuma".equals(astro);
        Path saida = outPath().resolve("ceu".equals(t)
            ? t + "-" + g + (comAstro ? "-" + astro : "")
                + "-s" + num(seed).longValue() + ".png"
            : t + "-s" + num(seed).longValue() + ".png");
        ultimaGerada = saida;
        List<String> comando = new ArrayList<>(List.of(
            binary.getText().trim(), "gerar",
            "--tipo", t,
            "--seed", String.valueOf(num(seed).longValue()),
            "--w", String.valueOf(num(width).intValue()),
            "--h", String.valueOf(num(height).intValue()),
            "--tempo", String.format(Locale.ROOT, "%.1f", tempo.getValue() / 10.0),
            "--sol-elev", String.format(Locale.ROOT, "%.2f", solElev.getValue() / 100.0),
            "--sol-azim", String.format(Locale.ROOT, "%.2f", solAzim.getValue() / 100.0),
            "--genero", g,
            "--out", saida.toString()));
        if (comAstro) {
            comando.addAll(List.of("--astronomia", astro));
            comando.addAll(List.of(
                "--sois", String.valueOf(num(nSois).intValue()),
                "--luas", String.valueOf(num(nLuas).intValue()),
                "--astro-ganho-galaxia",
                String.format(Locale.ROOT, "%.4f", num(ganhoGalaxia).doubleValue()),
                "--astro-ganho-nebulosa",
                String.format(Locale.ROOT, "%.4f", num(ganhoNebulosa).doubleValue()),
                "--astro-ganho-estrelas",
                String.format(Locale.ROOT, "%.4f", num(ganhoEstrelas).doubleValue()),
                "--ganho-luar",
                String.format(Locale.ROOT, "%.4f", num(ganhoLuar).doubleValue()),
                "--exposicao",
                String.format(Locale.ROOT, "%.4f", num(exposicao).doubleValue()),
                "--cor-forte",
                String.format(Locale.ROOT, "%.4f", num(corForte).doubleValue())));
            if (astroSobrescrever.isSelected()) {
                comando.addAll(List.of(
                    "--astro-t",
                    String.format(Locale.ROOT, "%.2f", num(astroT).doubleValue()),
                    "--astro-fase",
                    String.format(Locale.ROOT, "%.3f", num(astroFase).doubleValue())));
            }
        }
        if (!"manual".equals(String.valueOf(presetTempo.getSelectedItem()))) {
            comando.addAll(List.of("--tempo-atm",
                String.valueOf(presetTempo.getSelectedItem()),
                "--temp", String.format(Locale.ROOT, "%.1f", num(tempAr).doubleValue()),
                "--ur-baixa", String.format(Locale.ROOT, "%.2f", num(urBaixa).doubleValue()),
                "--ur-media", String.format(Locale.ROOT, "%.2f", num(urMedia).doubleValue()),
                "--ur-alta", String.format(Locale.ROOT, "%.2f", num(urAlta).doubleValue()),
                "--cape", String.format(Locale.ROOT, "%.0f", num(cape).doubleValue())));
            if (num(dtSim).doubleValue() > 0) {
                comando.addAll(List.of("--dt-sim",
                    String.format(Locale.ROOT, "%.0f", num(dtSim).doubleValue())));
            }
        }
        startEngine(comando, "gerar " + t, () -> {
            showImage(saida);
            refreshSamples();
            status.setText(" " + t + " seed " + num(seed).longValue() + " gerado");
        });
    }

    private void showImage(Path arquivo) {
        try {
            BufferedImage img = ImageIO.read(arquivo.toFile());
            if (img == null) {
                status.setText(" não consegui ler " + arquivo);
                return;
            }
            preview.setImage(img);
            previewWindowView.setImage(img);
            previewSummary.setText(arquivo.getFileName() + " " + img.getWidth() + "x" + img.getHeight());
        } catch (IOException e) {
            status.setText(" não consegui ler " + arquivo);
            append("erro lendo " + arquivo + ": " + e.getMessage());
        }
    }

    private void openImageFile() {
        JFileChooser fc = new JFileChooser(outPath().toFile());
        fc.setFileFilter(new FileNameExtensionFilter("Imagem (.png)", "png"));
        if (fc.showOpenDialog(this) == JFileChooser.APPROVE_OPTION) {
            showImage(fc.getSelectedFile().toPath());
            append("imagem aberta: " + fc.getSelectedFile().getName());
        }
    }

    private void saveCopy() {
        if (ultimaGerada == null || !Files.isRegularFile(ultimaGerada)) {
            append("gere uma textura antes de salvar");
            return;
        }
        JFileChooser fc = new JFileChooser(Path.of(".").toFile());
        fc.setSelectedFile(new File(ultimaGerada.getFileName().toString()));
        if (fc.showSaveDialog(this) == JFileChooser.APPROVE_OPTION) {
            try {
                Files.copy(ultimaGerada, fc.getSelectedFile().toPath(),
                    StandardCopyOption.REPLACE_EXISTING);
                append("textura salva em " + fc.getSelectedFile().getAbsolutePath());
            } catch (IOException e) {
                append("não consegui salvar: " + e.getMessage());
            }
        }
    }

    private void togglePreviewWindow() {
        if (previewWindow == null) {
            previewWindow = new JFrame("Ishtar: preview");
            Dimension scr = Toolkit.getDefaultToolkit().getScreenSize();
            previewWindow.setSize(Math.min(760, scr.width),
                                  Math.min(760, scr.height));
            previewWindow.add(previewWindowView);
            previewWindow.setLocationRelativeTo(this);
            previewWindow.addWindowListener(new WindowAdapter() {
                @Override public void windowClosed(WindowEvent e) { previewWindow = null; }
            });
            previewWindow.setVisible(true);
        } else {
            previewWindow.dispose();
            previewWindow = null;
        }
    }

    // ================================================================ tipos e parâmetros
    private void runCaptureAsync(List<String> cmd, java.util.function.Consumer<List<String>> done) {
        Thread t = new Thread(() -> {
            List<String> out = new ArrayList<>();
            try {
                Process p = iniciarProcesso(cmd);
                try (BufferedReader r = new BufferedReader(
                        new InputStreamReader(p.getInputStream(), StandardCharsets.UTF_8))) {
                    String line;
                    while ((line = r.readLine()) != null) out.add(line);
                }
                p.waitFor(30, TimeUnit.SECONDS);
            } catch (IOException e) {
                SwingUtilities.invokeLater(() -> append("erro ao rodar o gerador: " + e.getMessage()));
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
            SwingUtilities.invokeLater(() -> done.accept(out));
        }, "ishtar-captura");
        t.setDaemon(true);
        t.start();
    }

    /** Combo de tipos montado pelo próprio gerador, como as espécies do Enki. */
    private void loadTipos() {
        if (!validateBinary()) return;
        runCaptureAsync(List.of(binary.getText().trim(), "tipos"), linhas -> {
            List<String> nomes = new ArrayList<>();
            for (String line : linhas) {
                String[] f = line.split("\\|", 2);
                if (f.length == 2) nomes.add(f[0]);
            }
            if (nomes.isEmpty()) return;
            String atual = String.valueOf(tipo.getSelectedItem());
            tipo.removeAllItems();
            nomes.forEach(tipo::addItem);
            tipo.setSelectedItem(atual);
            syncTipoMode();
        });
    }

    /** Combo de gêneros montado pelo próprio gerador, comando generos. */
    private void loadGeneros() {
        if (!validateBinary()) return;
        runCaptureAsync(List.of(binary.getText().trim(), "generos"), linhas -> {
            List<String> nomes = new ArrayList<>();
            for (String line : linhas) {
                String[] f = line.split("\\|", 2);
                if (f.length == 2) nomes.add(f[0]);
            }
            if (nomes.isEmpty()) return;
            String atual = String.valueOf(genero.getSelectedItem());
            genero.removeAllItems();
            nomes.forEach(genero::addItem);
            genero.setSelectedItem(atual);
            syncTipoMode();
        });
    }

    private void loadParams(boolean force) {
        if ((paramsLoaded && !force) || !validateBinary()) return;
        runCaptureAsync(List.of(binary.getText().trim(), "params"), linhas -> {
            List<String[]> specs = new ArrayList<>();
            for (String line : linhas) {
                String[] f = line.split("\\|", 4);
                if (f.length == 4) specs.add(f);
            }
            if (specs.isEmpty()) {
                append("o gerador não devolveu parâmetros; pressione \"Recarregar do motor\".");
                return;
            }
            paramModel.setRowCount(0);
            for (String[] f : specs) {
                paramModel.addRow(new Object[] {f[0], f[1], valorAtual(f[1], f[3]), f[3]});
            }
            paramsLoaded = true;
            append(specs.size() + " parâmetros do gerador carregados na aba Avançado");
        });
    }

    private String valorAtual(String chave, String padrao) {
        return switch (chave) {
            case "seed" -> String.valueOf(num(seed).longValue());
            case "largura" -> String.valueOf(num(width).intValue());
            case "altura" -> String.valueOf(num(height).intValue());
            case "tempo" -> String.format(Locale.ROOT, "%.1f", tempo.getValue() / 10.0);
            case "sol_elev" -> String.format(Locale.ROOT, "%.2f", solElev.getValue() / 100.0);
            case "sol_azim" -> String.format(Locale.ROOT, "%.2f", solAzim.getValue() / 100.0);
            case "genero" -> String.valueOf(genero.getSelectedItem());
            default -> padrao;
        };
    }

    private void applyParams() {
        if (paramTable.isEditing()) paramTable.getCellEditor().stopCellEditing();
        for (int r = 0; r < paramModel.getRowCount(); r++) {
            String chave = String.valueOf(paramModel.getValueAt(r, 1));
            String val = String.valueOf(paramModel.getValueAt(r, 2)).trim();
            try {
                switch (chave) {
                    case "seed" -> seed.setValue(Long.parseLong(val));
                    case "largura" -> width.setValue(Integer.parseInt(val));
                    case "altura" -> height.setValue(Integer.parseInt(val));
                    case "tempo" -> tempo.setValue((int) Math.round(Double.parseDouble(val) * 10));
                    case "sol_elev" -> solElev.setValue((int) Math.round(Double.parseDouble(val) * 100));
                    case "sol_azim" -> solAzim.setValue((int) Math.round(Double.parseDouble(val) * 100));
                    case "genero" -> genero.setSelectedItem(val);
                    default -> append("parâmetro desconhecido: " + chave);
                }
            } catch (RuntimeException e) {
                append("valor inválido para " + chave + ": " + val);
            }
        }
        syncSliderLabels();
        append("parâmetros aplicados aos controles");
        if (aoVivo.isSelected()) liveTimer.restart();
    }

    // ================================================================ ao vivo
    private void wireLive() {
        tipo.addActionListener(e -> {
            syncTipoMode();
            liveTimer.restart();
        });
        genero.addActionListener(e -> {
            syncTipoMode();
            liveTimer.restart();
        });
        seed.addChangeListener(e -> liveTimer.restart());
        width.addChangeListener(e -> liveTimer.restart());
        height.addChangeListener(e -> liveTimer.restart());
        tempo.addChangeListener(e -> {
            syncSliderLabels();
            if (!tempo.getValueIsAdjusting()) liveTimer.restart();
        });
        solElev.addChangeListener(e -> {
            syncSliderLabels();
            if (!solElev.getValueIsAdjusting()) liveTimer.restart();
        });
        solAzim.addChangeListener(e -> {
            syncSliderLabels();
            if (!solAzim.getValueIsAdjusting()) liveTimer.restart();
        });
        presetAstronomia.addActionListener(e -> {
            syncTipoMode();
            liveTimer.restart();
        });
        astroSobrescrever.addActionListener(e -> {
            syncTipoMode();
            liveTimer.restart();
        });
        astroT.addChangeListener(e -> liveTimer.restart());
        astroFase.addChangeListener(e -> liveTimer.restart());
        animar.addActionListener(e -> {
            if (animar.isSelected()) animTimer.start();
            else animTimer.stop();
        });
        outDir.getDocument().addDocumentListener(new DocumentListener() {
            private void apply() { refreshSamples(); }
            @Override public void insertUpdate(DocumentEvent e) { apply(); }
            @Override public void removeUpdate(DocumentEvent e) { apply(); }
            @Override public void changedUpdate(DocumentEvent e) { apply(); }
        });
        JRootPane root = getRootPane();
        root.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW)
            .put(KeyStroke.getKeyStroke(KeyEvent.VK_ENTER, KeyEvent.CTRL_DOWN_MASK), "gerar");
        root.getActionMap().put("gerar", new AbstractAction() {
            @Override public void actionPerformed(java.awt.event.ActionEvent e) { gerarAtual(); }
        });
        root.getInputMap(JComponent.WHEN_IN_FOCUSED_WINDOW)
            .put(KeyStroke.getKeyStroke(KeyEvent.VK_S, KeyEvent.CTRL_DOWN_MASK), "salvar");
        root.getActionMap().put("salvar", new AbstractAction() {
            @Override public void actionPerformed(java.awt.event.ActionEvent e) {
                collect();
                saveConfig();
                append("configurações salvas em ishtar.properties");
            }
        });
    }

    // ================================================================ util
    private static JSpinner spin(Number valor, Comparable<?> min, Comparable<?> max, Number passo, String formato) {
        JSpinner sp = new JSpinner(new SpinnerNumberModel(valor, min, max, passo));
        sp.setEditor(new JSpinner.NumberEditor(sp, formato));
        JFormattedTextField tf = ((JSpinner.DefaultEditor) sp.getEditor()).getTextField();
        tf.setFocusLostBehavior(JFormattedTextField.COMMIT_OR_REVERT);
        tf.setColumns(7);
        sp.setPreferredSize(new Dimension(120, 26));
        tf.setHorizontalAlignment(JTextField.RIGHT);
        tf.setValue(valor);
        return sp;
    }

    private static Number num(JSpinner sp) {
        try {
            sp.commitEdit();
        } catch (java.text.ParseException ignored) {
            // mantém o último valor válido, como no Enki
        }
        return (Number) sp.getValue();
    }

    private int section(JPanel p, String titulo, int y) {
        JLabel l = new JLabel(titulo.toUpperCase(Locale.ROOT));
        l.setFont(l.getFont().deriveFont(Font.BOLD));
        l.setForeground(new Color(0x2E, 0x5A, 0x88));
        l.setBorder(new EmptyBorder(10, 0, 4, 0));
        GridBagConstraints c = new GridBagConstraints();
        c.gridx = 0;
        c.gridy = y;
        c.gridwidth = 2;
        c.anchor = GridBagConstraints.WEST;
        c.fill = GridBagConstraints.HORIZONTAL;
        p.add(l, c);
        return y + 1;
    }

    private int row(JPanel p, String rotulo, Component campo, int y) {
        GridBagConstraints a = new GridBagConstraints();
        a.gridx = 0;
        a.gridy = y;
        a.anchor = GridBagConstraints.WEST;
        a.insets = new Insets(2, 0, 2, 8);
        p.add(new JLabel(rotulo), a);
        GridBagConstraints b = new GridBagConstraints();
        b.gridx = 1;
        b.gridy = y;
        b.weightx = 1;
        b.fill = GridBagConstraints.HORIZONTAL;
        b.insets = new Insets(2, 0, 2, 0);
        p.add(campo, b);
        return y + 1;
    }

    private void dropFiles(JComponent alvo) {
        alvo.setTransferHandler(new TransferHandler() {
            @Override public boolean canImport(TransferSupport s) {
                return s.isDataFlavorSupported(DataFlavor.javaFileListFlavor);
            }

            @Override
            @SuppressWarnings("unchecked")
            public boolean importData(TransferSupport s) {
                try {
                    List<File> arquivos = (List<File>) s.getTransferable()
                        .getTransferData(DataFlavor.javaFileListFlavor);
                    boolean usou = false;
                    for (File f : arquivos) {
                        if (f.getName().toLowerCase(Locale.ROOT).endsWith(".png")) {
                            showImage(f.toPath());
                            append("imagem aberta: " + f.getName());
                            usou = true;
                        } else {
                            append("formato não reconhecido: " + f.getName());
                        }
                    }
                    return usou;
                } catch (Exception e) {
                    append("erro ao soltar arquivo: " + e.getMessage());
                    return false;
                }
            }
        });
    }

    /** Painel de imagem com escala proporcional e zoom, como o MapView do Enki. */
    private static final class ImageView extends JPanel {
        private BufferedImage img;
        private double zoom;

        ImageView() {
            setBackground(new Color(28, 30, 34));
            addMouseWheelListener(e -> {
                if (img == null) return;
                double base = zoom == 0 ? fitScale() : zoom;
                zoom = Math.max(0.05, Math.min(8.0, base * Math.pow(1.1, -e.getWheelRotation())));
                repaint();
            });
        }

        void setImage(BufferedImage i) {
            img = i;
            repaint();
        }

        void setZoom(double z) {
            zoom = z;
            repaint();
        }

        private double fitScale() {
            if (img == null) return 1.0;
            return Math.min(getWidth() / (double) img.getWidth(), getHeight() / (double) img.getHeight());
        }

        @Override protected void paintComponent(Graphics g0) {
            super.paintComponent(g0);
            Graphics2D g = (Graphics2D) g0;
            if (img == null) {
                g.setColor(Color.LIGHT_GRAY);
                String t = "escolha o tipo e aperte Gerar, ou mude um parâmetro";
                g.drawString(t, Math.max(8, (getWidth() - g.getFontMetrics().stringWidth(t)) / 2),
                    getHeight() / 2);
                return;
            }
            g.setRenderingHint(RenderingHints.KEY_INTERPOLATION,
                RenderingHints.VALUE_INTERPOLATION_BILINEAR);
            double k = zoom == 0 ? fitScale() : zoom;
            int w = Math.max(1, (int) Math.round(img.getWidth() * k));
            int h = Math.max(1, (int) Math.round(img.getHeight() * k));
            g.drawImage(img, (getWidth() - w) / 2, (getHeight() - h) / 2, w, h, null);
        }
    }

    public static void main(String[] args) throws Exception {
        if (args.length >= 2 && args[0].equals("--interface-png")) {
            int w = args.length >= 4 ? Integer.parseInt(args[2]) : 1280;
            int h = args.length >= 4 ? Integer.parseInt(args[3]) : 840;
            try { UIManager.setLookAndFeel(UIManager.getSystemLookAndFeelClassName()); } catch (Exception ignored) {}
            SwingUtilities.invokeAndWait(() -> {
                IshtarPreview f = new IshtarPreview(
                    Path.of("../target/release/ishtar"), Path.of("amostras"));
                f.setSize(w, h);
                f.setVisible(true);
                f.validate();
                f.getContentPane().doLayout();
                try { Thread.sleep(300); } catch (InterruptedException ignored) {}
                BufferedImage img = new BufferedImage(w, h, BufferedImage.TYPE_INT_ARGB);
                Graphics2D g = img.createGraphics();
                f.getContentPane().paintAll(g);
                g.dispose();
                try {
                    ImageIO.write(img, "png", Path.of(args[1]).toFile());
                } catch (IOException e) {
                    throw new RuntimeException(e);
                }
                f.dispose();
            });
            System.exit(0);
        }
        boolean headless = GraphicsEnvironment.isHeadless();
        Path binario = Path.of("../target/release/ishtar");
        Path saida = null;
        for (String arg : args) {
            if (arg.equals("--headless")) {
                headless = true;
            } else if (arg.endsWith("/ishtar") || arg.endsWith("\\ishtar.exe") || arg.equals("ishtar")) {
                binario = Path.of(arg);
            } else {
                saida = Path.of(arg);
            }
        }
        if (headless) {
            // gera os quatro tipos pelo caminho da interface e confere os PNG
            Path dir = saida != null ? saida : Files.createTempDirectory("ishtar-headless");
            Files.createDirectories(dir);
            int conferidas = 0;
            for (String t : TIPOS_PADRAO) {
                Path out = dir.resolve(t + "-s7.png");
                List<String> comando = List.of(binario.toString(), "gerar",
                    "--tipo", t, "--seed", "7", "--w", "256", "--h", "256",
                    "--tempo", "3.0", "--sol-elev", "0.65", "--sol-azim", "0.7",
                    "--genero", "cumulus",
                    "--out", out.toString());
                Process processo = iniciarProcesso(comando);
                System.out.print(new String(processo.getInputStream().readAllBytes(),
                    StandardCharsets.UTF_8));
                if (processo.waitFor() != 0) System.exit(1);
                BufferedImage lida = ImageIO.read(out.toFile());
                if (lida == null) {
                    System.err.println("textura não lida: " + out);
                    System.exit(1);
                }
                System.out.println(out.getFileName() + " " + lida.getWidth() + "x" + lida.getHeight());
                conferidas++;
            }
            System.out.println("Ishtar headless: " + conferidas + " texturas geradas e conferidas em " + dir);
            return;
        }
        try {
            UIManager.setLookAndFeel(UIManager.getSystemLookAndFeelClassName());
        } catch (Exception ignored) {
            // segue com o visual padrão
        }
        Path b = binario;
        Path s = saida;
        SwingUtilities.invokeLater(() -> new IshtarPreview(b, s).setVisible(true));
    }
}
