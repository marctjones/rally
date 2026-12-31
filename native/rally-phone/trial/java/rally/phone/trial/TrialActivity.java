package rally.phone.trial;

import android.util.Log;
import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;
import rally.phone.RallyActivity;

/** Unpacks Racket's files and the program at its first run, and starts them. */
public final class TrialActivity extends RallyActivity {
    static { System.loadLibrary("rally_trial"); }
    static native void start(String files, String tmp, String libraries);

    @Override protected void begin() {
        File to = new File(getFilesDir(), "program");
        new Thread(() -> {
            try {
                File done = new File(to, "unpacked");
                if (!done.exists()) { unpack(to); if (!done.createNewFile()) throw new IOException("no mark"); }
                start(to.getPath(), getCacheDir().getPath(), getApplicationInfo().nativeLibraryDir);
            } catch (IOException e) { Log.e("RallyTrial", "cannot unpack the program", e); }
        }).start();
    }
    private void unpack(File to) throws IOException {
        byte[] room = new byte[1 << 16];
        try (ZipInputStream in = new ZipInputStream(getAssets().open("program.zip"))) {
            for (ZipEntry e; (e = in.getNextEntry()) != null; ) {
                File f = new File(to, e.getName());
                if (!f.getCanonicalPath().startsWith(to.getCanonicalPath() + File.separator)) throw new IOException("outside: " + e.getName());
                if (e.isDirectory()) { f.mkdirs(); continue; }
                f.getParentFile().mkdirs();
                try (OutputStream out = new FileOutputStream(f)) { for (int n; (n = in.read(room)) > 0; ) out.write(room, 0, n); }
            }
        }
    }
}
