import java.awt.GraphicsEnvironment;
import java.awt.image.BufferedImage;
import java.io.File;
import java.io.IOException;
import java.util.Arrays;
import javax.imageio.ImageIO;
import javax.swing.ImageIcon;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.SwingUtilities;

/**
 * Preview minimo das amostras da Ishtar, no padrao dos launchers Java
 * do Enki e do Temenanki: Swing, sem dependencias, Java 17 ou maior.
 * Uso: java -cp out IshtarPreview [pasta-das-amostras]
 * Com --headless, so lista e confere as imagens, sem abrir janela.
 */
public class IshtarPreview {
    public static void main(String[] args) throws IOException {
        String pasta = "amostras";
        boolean headless = GraphicsEnvironment.isHeadless();
        for (String arg : args) {
            if (arg.equals("--headless")) {
                headless = true;
            } else {
                pasta = arg;
            }
        }
        File dir = new File(pasta);
        File[] arquivos = dir.listFiles((d, nome) -> nome.endsWith(".png"));
        if (arquivos == null || arquivos.length == 0) {
            System.err.println("nenhuma amostra PNG em " + dir.getPath());
            System.exit(1);
        }
        Arrays.sort(arquivos);
        JPanel painel = new JPanel();
        for (File arquivo : arquivos) {
            BufferedImage imagem = ImageIO.read(arquivo);
            if (imagem == null) {
                System.err.println("nao consegui ler " + arquivo.getPath());
                System.exit(1);
            }
            System.out.println(arquivo.getName() + " " + imagem.getWidth() + "x" + imagem.getHeight());
            if (!headless) {
                JLabel rotulo = new JLabel(arquivo.getName(), new ImageIcon(imagem), JLabel.CENTER);
                rotulo.setVerticalTextPosition(JLabel.BOTTOM);
                rotulo.setHorizontalTextPosition(JLabel.CENTER);
                painel.add(rotulo);
            }
        }
        if (headless) {
            System.out.println("preview headless: " + arquivos.length + " amostras conferidas");
            return;
        }
        SwingUtilities.invokeLater(() -> {
            JFrame janela = new JFrame("Ishtar Open Shaders-Processor");
            janela.setDefaultCloseOperation(JFrame.EXIT_ON_CLOSE);
            janela.add(new JScrollPane(painel));
            janela.setSize(1100, 700);
            janela.setVisible(true);
        });
    }
}
