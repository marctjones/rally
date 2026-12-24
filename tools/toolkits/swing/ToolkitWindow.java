// The windows of tools/toolkits/run.rkt in Swing, in a real window that nobody sees and that takes no focus. It has no title bar:
// only such a window may be transparent in Swing. Build it with
//   javac -d tools/toolkits/swing/classes tools/toolkits/swing/ToolkitWindow.java
import java.awt.*;
import javax.swing.*;

public class ToolkitWindow {
    static boolean told = false;

    public static void main(String[] args) {
        SwingUtilities.invokeLater(() -> show(args[0].equals("form")));
    }

    static void show(boolean form) {
        JFrame frame = new JFrame(form ? "Form" : "Small");
        frame.setUndecorated(true);
        frame.setOpacity(1f / 255);   // not 0: that is a window which gets no frames
        frame.setFocusableWindowState(false);
        frame.setAutoRequestFocus(false);
        JPanel all = new JPanel(new BorderLayout(12, 0)) {
            @Override public void paint(Graphics g) {
                super.paint(g);
                if (!told) { told = true; SwingUtilities.invokeLater(ToolkitWindow::tell); }
            }
        };
        if (form) fill(all, 24, 1000); else small(all);
        frame.setContentPane(all);
        frame.setSize(form ? 1200 : 400, form ? 800 : 300);
        frame.setLocationRelativeTo(null);
        frame.setVisible(true);
    }

    static void tell() {
        System.out.println("frame " + System.currentTimeMillis());
        System.out.flush();
        Thread end = new Thread(() -> {
            try { while (System.in.read() != -1) { } } catch (java.io.IOException e) { }
            System.exit(0);
        });
        end.setDaemon(true);
        end.start();
    }

    static void small(JPanel all) {
        all.setBorder(BorderFactory.createEmptyBorder(20, 20, 20, 20));
        JPanel line = new JPanel(new FlowLayout(FlowLayout.LEADING));
        line.add(new JLabel("Hello"));
        line.add(new JButton("OK"));
        all.add(line, BorderLayout.NORTH);
    }

    static void fill(JPanel all, int settings, int rows) {
        all.setBorder(BorderFactory.createEmptyBorder(10, 10, 10, 10));
        JPanel form = new JPanel();
        form.setLayout(new BoxLayout(form, BoxLayout.Y_AXIS));
        for (int i = 0; i < settings; i++) {
            JPanel line = new JPanel(new FlowLayout(FlowLayout.LEADING, 8, 2));
            JLabel label = new JLabel("Setting " + i);
            label.setPreferredSize(new Dimension(100, label.getPreferredSize().height));
            JTextField field = new JTextField("value " + i);
            field.setPreferredSize(new Dimension(260, field.getPreferredSize().height));
            line.add(label); line.add(field); line.add(new JCheckBox("Option " + i));
            form.add(line);
        }
        String[] data = new String[rows];
        for (int i = 0; i < rows; i++) data[i] = "Row " + i + ": some text in a list";
        all.add(form, BorderLayout.LINE_START);
        all.add(new JScrollPane(new JList<>(data)), BorderLayout.CENTER);
    }
}
