// The window and the scenarios of tools/host-bench.rkt, in Avalonia on its headless platform with Skia on the processor
// (rally #26). Run it as
//
//   dotnet run -c Release --project tools/avalonia-bench -- [--frames 200] [--only typing,scroll] [--rows 100000] [--start]
//
// frame: from the input to the pixels in memory: the dispatcher's work, layout, and a tick of the render timer, which paints
// on this thread. Each scenario says how many of its frames changed the pixels, so a frame that painted nothing shows.
// --start: the ms from the start of the process to the first frame of tools/start-bench.rkt's window, and no scenarios.
using System.Diagnostics;
using Avalonia;
using Avalonia.Controls;
using Avalonia.Headless;
using Avalonia.Input;
using Avalonia.Layout;
using Avalonia.Media;
using Avalonia.Media.Imaging;
using Avalonia.Styling;
using Avalonia.Themes.Fluent;
using Avalonia.Threading;

int frames = 200, rows = 100000;
string[]? only = null;
bool start = false;
for (int i = 0; i < args.Length; i++)
    switch (args[i])
    {
        case "--frames": frames = int.Parse(args[++i]); break;
        case "--rows": rows = int.Parse(args[++i]); break;
        case "--only": only = args[++i].Split(','); break;
        case "--start": start = true; break;
    }

AppBuilder.Configure<App>().UseSkia().UseHarfBuzz()
    .UseHeadless(new AvaloniaHeadlessPlatformOptions { UseHeadlessDrawing = false })
    .WithInterFont().SetupWithoutStarting();
Application.Current!.RequestedThemeVariant = ThemeVariant.Light;

void Frame() { Dispatcher.UIThread.RunJobs(); AvaloniaHeadlessPlatform.ForceRenderTimerTick(); }
Window Show(Control content, double w, double h)
{
    var window = new Window { Width = w, Height = h, Content = content };
    window.Show();
    window.SetRenderScaling(2);
    for (int i = 0; i < 10; i++) Frame();
    return window;
}
ListBox List(int n) => new() { ItemsSource = Enumerable.Range(0, n).Select(i => $"Row {i}: some text in a list").ToArray() };
(Control, List<TextBox>, List<CheckBox>, ListBox) Form(int settings, int n)
{
    var fields = Enumerable.Range(0, settings).Select(i => new TextBox { Text = $"value {i}", Width = 260 }).ToList();
    var boxes = Enumerable.Range(0, settings).Select(i => new CheckBox { Content = $"Option {i}" }).ToList();
    var form = new StackPanel { Spacing = 4 };
    for (int i = 0; i < settings; i++)
        form.Children.Add(new StackPanel
        {
            Orientation = Orientation.Horizontal, Spacing = 8,
            Children = { new TextBlock { Text = $"Setting {i}", Width = 100, VerticalAlignment = VerticalAlignment.Center }, fields[i], boxes[i] }
        });
    var list = List(n);
    var all = new Grid { Margin = new Thickness(10), ColumnSpacing = 12, ColumnDefinitions = new ColumnDefinitions("Auto,*") };
    Grid.SetColumn(list, 1);
    all.Children.Add(form); all.Children.Add(list);
    return (all, fields, boxes, list);
}

if (start)
{
    var (tree, _, _, _) = Form(12, 1000);
    var w = new Window { Width = 800, Height = 600, Content = tree };
    w.Show(); Frame();
    if (w.GetLastRenderedFrame() == null) throw new Exception("no frame");
    Console.WriteLine($"start {(DateTime.Now - Process.GetCurrentProcess().StartTime).TotalMilliseconds:F0} ms");
    return;
}

// ---- measuring ------------------------------------------------------------------------------------

bool Wanted(string name) => only == null || only.Contains(name);
long Sum(Window w)   // of the pixels the window shows now
{
    using var b = w.GetLastRenderedFrame()!;
    using var p = b.Lock();
    long sum = 17;
    unchecked
    {
        for (int y = 0; y < p.Size.Height; y++)
            for (int x = 0; x < p.RowBytes / 8; x++)
                sum = sum * 31 + System.Runtime.InteropServices.Marshal.ReadInt64(p.Address, y * p.RowBytes + x * 8);
    }
    return sum;
}
void Measure(string name, Window w, Action<int> input, Action<int>? prepare = null, int? times = null)
{
    if (!Wanted(name)) return;
    int n = times ?? frames;
    for (int i = 0; i < 200; i++) { prepare?.Invoke(i); input(i); Frame(); }   // the JIT compiles hot code again once it has run a while
    Thread.Sleep(300);
    GC.Collect();
    var ms = new List<double>();
    for (int i = 0; i < n; i++)
    {
        prepare?.Invoke(i);
        long t0 = Stopwatch.GetTimestamp();
        input(i); Frame();
        ms.Add(Stopwatch.GetElapsedTime(t0).TotalMilliseconds);
    }
    int changed = 0; long before = Sum(w);
    for (int i = 0; i < 6; i++) { prepare?.Invoke(i); input(i); Frame(); long now = Sum(w); if (now != before) changed++; before = now; }
    ms.Sort();
    double P(double p) => ms[Math.Min(ms.Count - 1, (int)(p * ms.Count))];
    Console.WriteLine($"{name,-13}{P(0.5),10:F2}{P(0.95),10:F2}{ms[^1],10:F2}{ms.Count(t => t > 8),10}{changed,8}/6");
}
Point Center(Window w, Control c) => c.TranslatePoint(new Point(c.Bounds.Width / 2, c.Bounds.Height / 2), w)!.Value;

// ---- the scenarios ---------------------------------------------------------------------------------

Console.WriteLine($"Avalonia {typeof(Application).Assembly.GetName().Version}, .NET {Environment.Version}, window 1200x800 at scale 2, {frames} frames a scenario, a list of {rows} rows");
Console.WriteLine($"{"scenario",-13}{"frame p50",10}{"frame p95",10}{"frame max",10}{"over 8 ms",10}{"painted",10}");
{
    var (tree, fields, boxes, list) = Form(24, rows);
    var w = Show(tree, 1200, 800);
    fields[0].Focus(); Frame();
    Measure("typing", w, i => w.KeyTextInput(((char)('a' + i % 26)).ToString()));
    Point a = Center(w, boxes[3]), b = Center(w, boxes[4]);
    Measure("hover", w, i => w.MouseMove(i % 2 == 0 ? a : b));
    var scroll = (ScrollViewer)list.Scroll!;
    double row = list.ContainerFromIndex(0)!.Bounds.Height;
    Measure("scroll", w, i => scroll.Offset += new Vector(0, i % 400 < 200 ? 3 * row : -3 * row));
    Measure("theme", w, i => Application.Current!.RequestedThemeVariant = i % 2 == 0 ? ThemeVariant.Dark : ThemeVariant.Light);
    Application.Current!.RequestedThemeVariant = ThemeVariant.Light;
    // everything painted again, from what the compositor holds of each control: the ground changes
    IBrush[] grounds = [Brushes.White, Brushes.WhiteSmoke];
    Measure("ground", w, i => w.Background = grounds[i % 2]);
    w.Close();
}
if (Wanted("layout-first") || Wanted("layout-one"))
{
    static Control Box() => new Border { Width = 8, Height = 4 };
    static StackPanel Boxes()
    {
        var column = new StackPanel();
        for (int i = 0; i < 100; i++)
        {
            var r = new StackPanel { Orientation = Orientation.Horizontal };
            for (int j = 0; j < 100; j++) r.Children.Add(Box());
            column.Children.Add(r);
        }
        return column;
    }
    var holder = new StackPanel();
    var w = Show(holder, 1200, 800);
    StackPanel? fresh = null;
    Measure("layout-first", w, _ => { holder.Children.Clear(); holder.Children.Add(fresh!); }, _ => fresh = Boxes(), Math.Min(frames, 30));
    holder.Children.Clear(); var last = Boxes(); holder.Children.Add(last); Frame();
    var one = (Border)((StackPanel)last.Children[^1]).Children[^1];
    Measure("layout-one", w, i => { one.Width = i % 2 == 0 ? 6 : 8; });
    one.Width = 5; Frame();
    if (one.Bounds.Width != 5) throw new Exception("a frame does not lay out");
    w.Close();
}

class App : Application
{
    public override void Initialize() => Styles.Add(new FluentTheme());
}
