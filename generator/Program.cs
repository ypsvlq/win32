namespace ZigWin32;

internal class Program {
    private static void Main(string[] args) {
        Environment.CurrentDirectory = AppDomain.CurrentDomain.BaseDirectory;

        var generator = new Generator();
        generator.Add("Windows.Win32.winmd");

        using var src = new StreamWriter("../../../../src/win32.zig") { NewLine = "\n" };
        using var test = new StreamWriter("../../../../src/test.zig") { NewLine = "\n" };

        generator.Generate(src, test);
    }
}
