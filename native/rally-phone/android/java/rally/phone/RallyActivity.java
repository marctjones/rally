package rally.phone;

import android.app.Activity;
import android.content.ComponentCallbacks2;
import android.content.Context;
import android.content.res.Configuration;
import android.graphics.Insets;
import android.os.Build;
import android.os.Bundle;
import android.os.SystemClock;
import android.provider.Settings;
import android.text.InputType;
import android.view.KeyEvent;
import android.view.MotionEvent;
import android.view.Surface;
import android.view.SurfaceHolder;
import android.view.SurfaceView;
import android.view.View;
import android.view.WindowInsets;
import android.view.inputmethod.BaseInputConnection;
import android.view.inputmethod.EditorInfo;
import android.view.inputmethod.InputConnection;
import android.view.inputmethod.InputMethodManager;
import android.window.OnBackInvokedCallback;
import android.window.OnBackInvokedDispatcher;
import java.nio.charset.StandardCharsets;

/** The one activity of a program made with Rally: it tells the library (host.c) what it hears, and does what onCommands is asked for. The program's own
 *  class extends it, loads its library, and starts Racket in begin(). Android may end it and make another while Racket runs on. */
public abstract class RallyActivity extends Activity implements SurfaceHolder.Callback {
    static { System.loadLibrary("rally_phone"); }
    private static boolean begun;

    /** Called once in a process, by the first activity: starts the thread that runs Racket. */
    protected abstract void begin();

    native void attach();
    native void detach(boolean finishing);
    native void surface(Surface s);
    native void state(float density, int w, int h, int[] insets, boolean active, float rate);
    native void pointer(int type, int device, int button, int clicks, int id, int mods, float pressure, float x, float y, long ms);
    native void wheel(int mods, float x, float y, float dx, float dy, long ms);
    native void key(boolean down, boolean repeat, int mods, int named, int types, int unshifted, long ms);
    native void edit(byte[] utf8, int chars, boolean composing, int action);
    native void back();
    native void life(int life, int ms);
    native void memoryLow();
    native void look(boolean dark, float text, boolean calm, boolean rtl, int accent);

    private Screen screen;
    private final int[] insets = new int[9];
    private int wide, high, field, fieldKind;
    private boolean active, takesBack;
    private Object backCallback;                      // an OnBackInvokedCallback, from Android 13 on

    @Override protected void onCreate(Bundle saved) {
        super.onCreate(saved);
        attach();
        getWindow().setDecorFitsSystemWindows(false);       // Rally keeps clear of the bars itself
        screen = new Screen(this);
        setContentView(screen);
        screen.getHolder().addCallback(this);
        screen.setOnApplyWindowInsetsListener((v, all) -> { hearInsets(all); return WindowInsets.CONSUMED; });
        tellLook(getResources().getConfiguration());
        screen.requestFocus();
        if (!begun) { begun = true; begin(); }
    }
    @Override protected void onDestroy() { detach(isFinishing() && !isChangingConfigurations()); super.onDestroy(); }
    @Override protected void onStart() { super.onStart(); life(2, 0); }
    @Override protected void onResume() { super.onResume(); life(1, 0); }
    @Override protected void onPause() { life(2, 0); super.onPause(); }
    @Override protected void onStop() { life(3, 5000); super.onStop(); }
    @Override public void onWindowFocusChanged(boolean on) { super.onWindowFocusChanged(on); active = on; tellState(); }
    @Override public void onConfigurationChanged(Configuration c) { super.onConfigurationChanged(c); tellLook(c); tellState(); }
    @Override public void onTrimMemory(int level) {
        super.onTrimMemory(level);
        if (level == ComponentCallbacks2.TRIM_MEMORY_RUNNING_CRITICAL || level >= ComponentCallbacks2.TRIM_MEMORY_BACKGROUND) memoryLow();
    }

    // ---- the surface ----
    @Override public void surfaceCreated(SurfaceHolder h) {}
    @Override public void surfaceChanged(SurfaceHolder h, int format, int w, int hi) { wide = w; high = hi; tellState(); surface(h.getSurface()); }
    @Override public void surfaceDestroyed(SurfaceHolder h) { surface(null); }
    private void hearInsets(WindowInsets all) {
        Insets safe = all.getInsets(WindowInsets.Type.systemBars() | WindowInsets.Type.displayCutout());
        Insets ime = all.getInsets(WindowInsets.Type.ime());
        Insets gestures = all.getInsets(WindowInsets.Type.systemGestures());
        int[] now = {safe.left, safe.top, safe.right, safe.bottom, ime.bottom, gestures.left, gestures.top, gestures.right, gestures.bottom};
        System.arraycopy(now, 0, insets, 0, 9);
        tellState();
    }
    private void tellState() {
        if (wide > 0) state(getResources().getDisplayMetrics().density, wide, high, insets, active, getDisplay() == null ? 0 : getDisplay().getRefreshRate());
    }
    private void tellLook(Configuration c) {
        boolean dark = (c.uiMode & Configuration.UI_MODE_NIGHT_MASK) == Configuration.UI_MODE_NIGHT_YES;
        boolean calm = Settings.Global.getFloat(getContentResolver(), Settings.Global.ANIMATOR_DURATION_SCALE, 1) == 0;
        int accent = Build.VERSION.SDK_INT >= 31 ? getColor(dark ? android.R.color.system_accent1_200 : android.R.color.system_accent1_600) : 0;
        look(dark, c.fontScale, calm, c.getLayoutDirection() == View.LAYOUT_DIRECTION_RTL, accent);
    }

    // ---- what Racket asks for; the bits of `what` are core.h's half_command ----
    void onCommands(int what, boolean keyboard, boolean back, int field, int kind) {
        if ((what & 4) != 0 && field != this.field) {
            this.field = field; fieldKind = kind;
            input().restartInput(screen);
        }
        if ((what & 2) != 0) {
            if (keyboard) { screen.requestFocus(); input().showSoftInput(screen, 0); }
            else input().hideSoftInputFromWindow(screen.getWindowToken(), 0);
        }
        if ((what & 8) != 0 && back != takesBack) { takesBack = back; hearBack(back); }
        if ((what & 16) != 0) moveTaskToBack(true);
    }
    private InputMethodManager input() { return (InputMethodManager) getSystemService(Context.INPUT_METHOD_SERVICE); }
    private void hearBack(boolean on) {
        if (Build.VERSION.SDK_INT < 33) return;                  // there onBackPressed comes
        if (backCallback == null) backCallback = (OnBackInvokedCallback) this::back;
        if (on) getOnBackInvokedDispatcher().registerOnBackInvokedCallback(OnBackInvokedDispatcher.PRIORITY_DEFAULT, (OnBackInvokedCallback) backCallback);
        else getOnBackInvokedDispatcher().unregisterOnBackInvokedCallback((OnBackInvokedCallback) backCallback);
    }
    @Override public void onBackPressed() { if (takesBack) back(); else moveTaskToBack(true); }

    static int mods(int meta) {
        return ((meta & KeyEvent.META_SHIFT_ON) != 0 ? 1 : 0) | ((meta & KeyEvent.META_CTRL_ON) != 0 ? 2 : 0)
            | ((meta & KeyEvent.META_ALT_ON) != 0 ? 4 : 0) | ((meta & KeyEvent.META_META_ON) != 0 ? 8 : 0);
    }

    /** The surface, which has the focus for keys and the input method. */
    private final class Screen extends SurfaceView {
        private float lastX, lastY;
        private long lastPress;
        private int clicks = 1;
        Screen(Context c) { super(c); setFocusable(true); setFocusableInTouchMode(true); }

        // ---- pointers: 1 down, 2 move, 3 up, 4 leave, 5 cancel ----
        @Override public boolean onTouchEvent(MotionEvent e) {
            int at = e.getActionIndex();
            switch (e.getActionMasked()) {
                case MotionEvent.ACTION_DOWN:
                    float near = 24 * getResources().getDisplayMetrics().density;
                    boolean again = e.getEventTime() - lastPress < 300 && Math.abs(e.getX() - lastX) < near && Math.abs(e.getY() - lastY) < near;
                    clicks = again ? clicks + 1 : 1;
                    lastPress = e.getEventTime(); lastX = e.getX(); lastY = e.getY();
                    tell(e, 1, at); return true;
                case MotionEvent.ACTION_POINTER_DOWN: tell(e, 1, at); return true;
                case MotionEvent.ACTION_UP: case MotionEvent.ACTION_POINTER_UP: tell(e, 3, at); return true;
                case MotionEvent.ACTION_CANCEL: for (int i = 0; i < e.getPointerCount(); i++) tell(e, 5, i); return true;
                case MotionEvent.ACTION_MOVE:
                    for (int i = 0; i < e.getPointerCount(); i++) {
                        for (int h = 0; h < e.getHistorySize(); h++)
                            pointer(2, device(e, i), 0, 1, e.getPointerId(i), mods(e.getMetaState()), e.getHistoricalPressure(i, h),
                                    e.getHistoricalX(i, h), e.getHistoricalY(i, h), e.getHistoricalEventTime(h));
                        tell(e, 2, i);
                    }
                    return true;
                default: return false;
            }
        }
        @Override public boolean onGenericMotionEvent(MotionEvent e) {
            switch (e.getActionMasked()) {
                case MotionEvent.ACTION_HOVER_MOVE: case MotionEvent.ACTION_HOVER_ENTER: tell(e, 2, 0); return true;
                case MotionEvent.ACTION_HOVER_EXIT: tell(e, 4, 0); return true;
                case MotionEvent.ACTION_SCROLL:
                    wheel(mods(e.getMetaState()), e.getX(), e.getY(), 120 * e.getAxisValue(MotionEvent.AXIS_HSCROLL), -120 * e.getAxisValue(MotionEvent.AXIS_VSCROLL), e.getEventTime());
                    return true;
                default: return super.onGenericMotionEvent(e);
            }
        }
        private int device(MotionEvent e, int i) {
            int t = e.getToolType(i);
            return t == MotionEvent.TOOL_TYPE_MOUSE ? 1 : t == MotionEvent.TOOL_TYPE_STYLUS || t == MotionEvent.TOOL_TYPE_ERASER ? 3 : 2;
        }
        private void tell(MotionEvent e, int type, int i) {
            int b = e.getButtonState();
            int button = (b & (MotionEvent.BUTTON_SECONDARY | MotionEvent.BUTTON_STYLUS_PRIMARY)) != 0 ? 3 : (b & MotionEvent.BUTTON_TERTIARY) != 0 ? 2 : 1;
            pointer(type, device(e, i), type == 2 || type == 4 ? 0 : button, clicks, e.getPointerId(i), mods(e.getMetaState()), e.getPressure(i), e.getX(i), e.getY(i), e.getEventTime());
        }

        // ---- keys ----
        @Override public boolean onKeyDown(int code, KeyEvent e) { return hear(code, e, true) || super.onKeyDown(code, e); }
        @Override public boolean onKeyUp(int code, KeyEvent e) { return hear(code, e, false) || super.onKeyUp(code, e); }
        private boolean hear(int code, KeyEvent e, boolean down) {
            if (code == KeyEvent.KEYCODE_BACK || e.isSystem()) return false;
            int named = named(code);
            // what it types without Control and Alt, so that a shortcut has its letter
            int types = named != 0 ? 0 : e.getUnicodeChar(e.getMetaState() & ~(KeyEvent.META_CTRL_MASK | KeyEvent.META_ALT_MASK | KeyEvent.META_META_MASK));
            if (named == 0 && types <= 0) return false;          // a modifier alone, or a dead key
            key(down, e.getRepeatCount() > 0, mods(e.getMetaState()), named, types, named != 0 ? 0 : e.getUnicodeChar(0), e.getEventTime());
            return true;
        }
        private int named(int code) {                            // enum ph_named
            if (code >= KeyEvent.KEYCODE_F1 && code <= KeyEvent.KEYCODE_F12) return 64 + code - KeyEvent.KEYCODE_F1;
            switch (code) {
                case KeyEvent.KEYCODE_ENTER: case KeyEvent.KEYCODE_NUMPAD_ENTER: return 1;
                case KeyEvent.KEYCODE_TAB: return 2;
                case KeyEvent.KEYCODE_DEL: return 3;
                case KeyEvent.KEYCODE_FORWARD_DEL: return 4;
                case KeyEvent.KEYCODE_INSERT: return 5;
                case KeyEvent.KEYCODE_ESCAPE: return 6;
                case KeyEvent.KEYCODE_DPAD_LEFT: return 7;
                case KeyEvent.KEYCODE_DPAD_RIGHT: return 8;
                case KeyEvent.KEYCODE_DPAD_UP: return 9;
                case KeyEvent.KEYCODE_DPAD_DOWN: return 10;
                case KeyEvent.KEYCODE_MOVE_HOME: return 11;
                case KeyEvent.KEYCODE_MOVE_END: return 12;
                case KeyEvent.KEYCODE_PAGE_UP: return 13;
                case KeyEvent.KEYCODE_PAGE_DOWN: return 14;
                case KeyEvent.KEYCODE_MENU: return 15;
                case KeyEvent.KEYCODE_SPACE: return 16;
                default: return 0;
            }
        }

        // ---- the input method. It isn't told what is in the text yet (#971): it types and composes, and corrects nothing. ----
        @Override public boolean onCheckIsTextEditor() { return field != 0; }
        @Override public InputConnection onCreateInputConnection(EditorInfo info) {
            if (field == 0) return null;
            info.inputType = InputType.TYPE_CLASS_TEXT | (fieldKind == 8 ? InputType.TYPE_TEXT_VARIATION_PASSWORD : InputType.TYPE_TEXT_FLAG_NO_SUGGESTIONS);
            info.imeOptions = EditorInfo.IME_FLAG_NO_EXTRACT_UI | EditorInfo.IME_FLAG_NO_FULLSCREEN | EditorInfo.IME_ACTION_NONE;
            return new Typed(this);
        }
    }

    private final class Typed extends BaseInputConnection {
        private String composed = "";
        Typed(View v) { super(v, false); }
        private boolean send(String s, boolean composing, int action) {
            composed = composing ? s : "";
            edit(s.getBytes(StandardCharsets.UTF_8), s.codePointCount(0, s.length()), composing, action);
            return true;
        }
        @Override public boolean commitText(CharSequence s, int caret) { return send(s.toString(), false, 0); }
        @Override public boolean setComposingText(CharSequence s, int caret) { return send(s.toString(), s.length() > 0, 0); }
        @Override public boolean finishComposingText() { return composed.isEmpty() || send(composed, false, 0); }
        @Override public boolean setComposingRegion(int from, int to) { return true; }
        @Override public boolean performEditorAction(int action) { return send("", false, 1); }
        @Override public boolean deleteSurroundingText(int before, int after) {
            for (int i = 0; i < before; i++) press(3);
            for (int i = 0; i < after; i++) press(4);
            return true;
        }
        @Override public boolean deleteSurroundingTextInCodePoints(int before, int after) { return deleteSurroundingText(before, after); }
        private void press(int named) {
            long t = SystemClock.uptimeMillis();
            key(true, false, 0, named, 0, 0, t);
            key(false, false, 0, named, 0, 0, t);
        }
    }
}
