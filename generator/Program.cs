namespace ZigWin32;

internal class Program {
    private static void Main(string[] args) {
        Environment.CurrentDirectory = AppDomain.CurrentDomain.BaseDirectory;

        var metadata = new Metadata();
        metadata.Add("Windows.Win32.winmd");
        metadata.Add("Microsoft.Direct3D.D3D12.winmd");

        using var src = new StreamWriter("../../../../src/win32.zig") { NewLine = "\n" };
        using var test = new StreamWriter("../../../../src/test.zig") { NewLine = "\n" };

        var generator = new Generator(metadata);
        generator.Generate(src, test);
    }
}
