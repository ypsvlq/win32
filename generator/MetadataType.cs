using System.Reflection.Metadata;

namespace ZigWin32;

class MetadataType(string? ns, string name) {
    public string? Namespace = ns;
    public string Name = name;
    public ArrayShape ArrayShape;
    public int Pointers;
}
