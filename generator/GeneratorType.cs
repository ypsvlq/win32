using System.Reflection.Metadata;

namespace ZigWin32;

class GeneratorType(string? ns, string name) {
    public string? Namespace = ns;
    public string Name = name;
    public ArrayShape ArrayShape;
    public int Pointers;

    public string ZigType(HashSet<string> interfaceNames, Dictionary<string, int>? names = null, bool constant = false) {
        var result = "";
        var pointers = Pointers;
        if (interfaceNames.Contains(Name)) {
            pointers++;
        }
        if (ArrayShape.Rank > 0) {
            result += $"[{ArrayShape.Sizes[0]}]";
        }
        for (int i = 1; i <= pointers; i++) {
            result += (Name == "Void" && i == pointers ? "?*" : "[*c]");
        }
        if (Namespace != null && names != null && names.TryGetValue(Name, out var count)) {
            if (count > 1) {
                result += $"{Namespace.Substring(Namespace.LastIndexOf('.') + 1)}_";
            }
        }
        if (constant && pointers > 0) {
            result += "const ";
        }
        if (Name == "Void" && pointers > 0) {
            result += "anyopaque";
        } else {
            result += Name switch {
                "Void" => "void",
                "Boolean" => "bool",
                "Char" => "u16",
                "SByte" => "i8",
                "Byte" => "u8",
                "Int16" => "i16",
                "UInt16" => "u16",
                "Int32" => "i32",
                "UInt32" => "u32",
                "Int64" => "i64",
                "UInt64" => "u64",
                "Single" => "f32",
                "Double" => "f64",
                "IntPtr" => "isize",
                "UIntPtr" => "usize",
                "Guid" => "GUID",
                _ => Name,
            };
        }
        return result;
    }

    public bool IsPrimitive(HashSet<string> interfaceNames) {
        return Pointers > 0 || interfaceNames.Contains(Name) || Name switch {
            "Void" or "Boolean" or "Char" or "SByte" or "Byte" or "Int16" or "UInt16" or "Int32" or "UInt32" or "Int64" or "UInt64" or "Single" or "Double" or "IntPtr" or "UIntPtr" => true,
            _ => false,
        };
    }
}
