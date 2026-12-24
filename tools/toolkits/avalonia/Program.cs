// The windows of tools/toolkits/run.rkt in Avalonia, in a real window that nobody sees and that takes no focus. Build it with
//   dotnet build -c Release tools/toolkits/avalonia
using System.Runtime.InteropServices;
using Avalonia;
using Avalonia.Controls;
using Avalonia.Controls.ApplicationLifetimes;
using Avalonia.Layout;
using Avalonia.Themes.Fluent;
using Avalonia.Threading;

AppBuilder.Configure<App>().UsePlatformDetect().With(new MacOSPlatformOptions { ShowInDock = false })
    .WithInterFont().StartWithClassicDesktopLifetime(args);

class App : Application
{
    [DllImport("/usr/lib/libobjc.A.dylib")] static extern IntPtr sel_registerName(string name);
    [DllImport("/usr/lib/libobjc.A.dylib", EntryPoint = "objc_msgSend")] static extern void Send(IntPtr o, IntPtr selector, double v);
    [DllImport("/usr/lib/libobjc.A.dylib", EntryPoint = "objc_msgSend")] static extern void Send(IntPtr o, IntPtr selector, byte v);

    public override void Initialize() => Styles.Add(new FluentTheme());

    public override void OnFrameworkInitializationCompleted()
    {
        var life = (IClassicDesktopStyleApplicationLifetime)ApplicationLifetime!;
        bool form = life.Args![0] == "form";
        var w = new Window
        {
            Title = form ? "Form" : "Small", Width = form ? 1200 : 400, Height = form ? 800 : 300,
            Content = form ? Form(24, 1000) : Small(), ShowActivated = false
        };
        var ns = w.TryGetPlatformHandle()!.Handle;
        if (w.TryGetPlatformHandle() is Avalonia.Platform.IMacOSTopLevelPlatformHandle mac) ns = mac.NSWindow;
        Send(ns, sel_registerName("setAlphaValue:"), 1.0 / 255);   // not 0: that is a window which gets no frames
        Send(ns, sel_registerName("setHasShadow:"), (byte)0);
        Send(ns, sel_registerName("setIgnoresMouseEvents:"), (byte)1);
        // the second tick comes when what the first one drew has been handed on
        w.Opened += (_, _) => w.RequestAnimationFrame(_ => w.RequestAnimationFrame(_ => Dispatcher.UIThread.Post(Tell)));
        life.MainWindow = w;
        base.OnFrameworkInitializationCompleted();
    }

    static void Tell()
    {
        Console.WriteLine($"frame {DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()}");
        Console.Out.Flush();
        new Thread(() => { while (Console.In.Read() != -1) { } Environment.Exit(0); }) { IsBackground = true }.Start();
    }

    static Control Small() => new StackPanel
    {
        Margin = new Thickness(20), Spacing = 8, Children = { new TextBlock { Text = "Hello" }, new Button { Content = "OK" } }
    };

    static Control Form(int settings, int rows)
    {
        var form = new StackPanel { Spacing = 4 };
        for (int i = 0; i < settings; i++)
            form.Children.Add(new StackPanel
            {
                Orientation = Orientation.Horizontal, Spacing = 8,
                Children =
                {
                    new TextBlock { Text = $"Setting {i}", Width = 100, VerticalAlignment = VerticalAlignment.Center },
                    new TextBox { Text = $"value {i}", Width = 260 }, new CheckBox { Content = $"Option {i}" }
                }
            });
        var list = new ListBox { ItemsSource = Enumerable.Range(0, rows).Select(i => $"Row {i}: some text in a list").ToArray() };
        var all = new Grid { Margin = new Thickness(10), ColumnSpacing = 12, ColumnDefinitions = new ColumnDefinitions("Auto,*") };
        Grid.SetColumn(list, 1);
        all.Children.Add(form); all.Children.Add(list);
        return all;
    }
}
