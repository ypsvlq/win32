using System.Reflection;
using System.Runtime.InteropServices;

namespace ZigWin32;

class Generator {
    Metadata _metadata;
    Dictionary<string, int> _names = [];
    HashSet<string> _interfaceNames = [];

    public Generator(Metadata metadata) {
        _metadata = metadata;

        foreach (var (ns, nsTypes) in metadata.Namespaces) {
            foreach (var (name, list) in nsTypes) {
                foreach (var type in list) {
                    if (name == "Apis") {
                        foreach (var method in type.Methods) {
                            _names.TryAdd(method.Name, 0);
                            _names[method.Name]++;
                        }
                        foreach (var field in type.Fields) {
                            _names.TryAdd(field.Name, 0);
                            _names[field.Name]++;
                        }
                    }
                    if (type.BaseType == null) {
                        _interfaceNames.Add(name);
                    }
                    if (type.BaseType == "Enum") {
                        foreach (var field in type.Fields.Skip(1)) {
                            _names.TryAdd(field.Name, 0);
                            _names[field.Name]++;
                        }
                    } else {
                        if (!type.Attributes.ContainsKey("SupportedArchitectureAttribute")) {
                            _names.TryAdd(name, 0);
                            _names[name]++;
                        }
                    }
                }
            }
        }
    }

    public void Generate(StreamWriter src, StreamWriter test) {
        SortedDictionary<string, string> typedefs = [];
        SortedDictionary<string, string> types = [];
        SortedDictionary<string, string> interfaces = [];
        SortedDictionary<string, string> functions = [];
        SortedDictionary<string, string> constants = [];

        foreach (var (ns, nsTypes) in _metadata.Namespaces) {
            foreach (var (name, list) in nsTypes) {
                if (name == "Apis") {
                    var info = list.Single();
                    foreach (var method in info.Methods) {
                        if (method.Module == "FORCEINLINE") {
                            functions.Add(method.Name, $$"""
                                fn {{method.Name}}({{GenerateMethodSignature(method, 0)}} {
                                    return {{FormatConstant((string)method.Attributes["ConstantAttribute"].FixedArguments[0], method.Signature.ReturnType)}};
                                }
                                """);
                        } else {
                            switch (method.Name) {
                                case "CreateDispatcherQueueController":
                                case "RoCreateNonAgilePropertySet":
                                case "RoCreatePropertySetSerializer": {
                                    continue;
                                }
                            }
                            var module = Path.GetFileNameWithoutExtension(method.Module!).ToLowerInvariant();
                            if (s_missingModules.Contains(module)) {
                                continue;
                            }
                            var callingConvention = (method.ImportAttributes.HasFlag(MethodImportAttributes.CallingConventionCDecl) ? CallingConvention.Cdecl : CallingConvention.Winapi);
                            var signature = GenerateMethodSignature(method, callingConvention);
                            if (method.Attributes.TryGetValue("SupportedArchitectureAttribute", out var attribute)) {
                                var architecture = (Architecture)attribute.FixedArguments[0];
                                functions.TryAdd(method.Name, $"const {method.Name} = switch (arch) {{\n");
                                functions[method.Name] += $"    {ArchitectureCase(architecture)} => @extern(*const fn ({signature}, .{{ .name = \"{method.Name}\", .library_name = \"{module}\" }}),\n";
                            } else {
                                switch (method.Name) {
                                    case "GetDeviceID": {
                                        functions.Add($"{method.Name}_{module}", $"const {method.Name}_{module} = @extern(*const fn ({signature}, .{{ .name = \"{method.Name}\", .library_name = \"{module}\" }});");
                                        break;
                                    }
                                    default: {
                                        functions.Add(method.Name, $"extern \"{module}\" fn {method.Name}({signature};");
                                        break;
                                    }
                                }
                            }
                        }
                    }
                    foreach (var field in info.Fields) {
                        var value = "";
                        switch (field.Type.Name) {
                            case "String": {
                                value += " = ";
                                var unicode = !field.Attributes.ContainsKey("NativeEncodingAttribute");
                                if (unicode) value += "L(";
                                value += "\"";
                                foreach (var c in (string)field.DefaultValue!) {
                                    value += c switch {
                                        '\\' => @"\\",
                                        '\n' => @"\n",
                                        < ' ' => $@"\x{(int)c:x2}",
                                        _ => c.ToString(),
                                    };
                                }
                                value += "\"";
                                if (unicode) value += ")";
                                break;
                            }
                            case "Guid": {
                                value = ZigGuid(field.Attributes["GuidAttribute"].FixedArguments);
                                break;
                            }
                            case "PROPERTYKEY":
                            case "DEVPROPKEY": {
                                var constant = ((string)field.Attributes["ConstantAttribute"].FixedArguments[0])[1..].Replace("}", "").Split(',', StringSplitOptions.TrimEntries);
                                value = $".{{ .fmtid = {ZigGuid(constant)}, .pid = {constant[11]} }}";
                                break;
                            }
                            case "SID_IDENTIFIER_AUTHORITY": {
                                value = $".{{ .Value = .{{ {((string)field.Attributes["ConstantAttribute"].FixedArguments[0])[1..^1]} }} }}";
                                break;
                            }
                            case "CONDITION_VARIABLE":
                            case "INIT_ONCE":
                            case "SRWLOCK": {
                                value = $".{{ .Ptr = @ptrFromInt({(string)field.Attributes["ConstantAttribute"].FixedArguments[0]}) }}";
                                break;
                            }
                            default: {
                                value = FormatConstant(field.DefaultValue!.ToString()!, field.Type);
                                break;
                            }
                        }
                        if (field.Type.Name != "String") {
                            value = $": {ZigType(ResolveType(field.Type))} = {value}";
                        }
                        constants.Add(field.Name, value);
                    }
                } else {
                    switch (list[0].BaseType) {
                        case "Attribute": {
                            break;
                        }
                        case null: {
                            switch (name) {
                                case "ICompositionCapabilitiesInteropFactory":
                                case "ICompositorDesktopInterop":
                                case "ICompositorInterop":
                                case "ICompositorInterop2":
                                case "IGraphicsEffectD2D1Interop": {
                                    continue;
                                }
                            }

                            var info = list.Single();
                            var self = (_names[name] > 1 ? $"{ns.Substring(ns.LastIndexOf('.') + 1)}_{name}" : name);
                            if (info.Attributes.TryGetValue("GuidAttribute", out var attribute)) {
                                constants.Add($"IID_{self}", $": GUID = {ZigGuid(attribute.FixedArguments)}");
                            }

                            var value = "";

                            Stack<Metadata.TypeInfo> parents = [];
                            var parent = info.Parent;
                            while (parent != null) {
                                var type = _metadata.Namespaces[parent.Item1][parent.Item2].Single();
                                parents.Push(type);
                                parent = type.Parent;
                            }

                            var methods = parents.SelectMany(parent => parent.Methods).Concat(info.Methods);

                            var overloads = methods.Select(method => method.Name)
                                .GroupBy(x => x)
                                .Where(group => group.Count() > 1)
                                .ToDictionary(group => group.Key, _ => 1);

                            HashSet<string> methodNames = [];

                            foreach (var method in methods) {
                                var methodName = method.Name;
                                if (overloads.TryGetValue(method.Name, out var count)) {
                                    methodName += $"_{count}";
                                    overloads[method.Name]++;
                                }
                                methodName = ZigName(methodName);
                                value += $"        {methodName}: *const fn (self: *{self}{GenerateMethodSignature(method, CallingConvention.ThisCall, ", ")},\n";
                                methodNames.Add(methodName);
                            }
                            value += "    };";

                            overloads = overloads.Keys.ToDictionary(key => key, _ => 1);

                            foreach (var method in methods) {
                                var methodName = method.Name;
                                if (overloads.TryGetValue(method.Name, out var count)) {
                                    methodName += $"_{count}";
                                    overloads[method.Name]++;
                                }
                                methodName = ZigName(methodName);

                                value += $"\n    pub fn {methodName}(self: *{self}{GenerateMethodSignature(method, 0, ", ", methodNames)} {{\n        ";
                                var returnType = ResolveType(method.Signature.ReturnType, true);
                                var primitive = TypeIsPrimitive(returnType);
                                if (!primitive) {
                                    value += $"var result: {ZigType(returnType)} = undefined;\n        ";
                                } else {
                                    value += "return ";
                                }
                                value += $"self.lpVtbl.{methodName}(self";
                                if (!primitive) {
                                    value += ", &result";
                                }
                                foreach (var parameter in method.Parameters.Where(parameter => parameter.Name.Length > 0)) {
                                    value += ", ";
                                    if (_names.ContainsKey(parameter.Name) || methodNames.Contains(parameter.Name)) {
                                        value += $"{parameter.Name}_";
                                    } else {
                                        value += ZigName(parameter.Name, true);
                                    }
                                }
                                value += ");\n";
                                if (!primitive) {
                                    value += "        return result;\n";
                                }
                                value += "    }";
                            }

                            interfaces.Add(self, value);
                            break;
                        }
                        case "Enum": {
                            if (list.All(info => info.Attributes.ContainsKey("SupportedArchitectureAttribute"))) {
                                foreach (var info in list) {
                                    var architecture = (Architecture)info.Attributes["SupportedArchitectureAttribute"].FixedArguments[0];
                                    foreach (var field in info.Fields.Skip(1)) {
                                        constants.TryAdd(field.Name, $" = switch (arch) {{\n");
                                        constants[field.Name] += $"    {ArchitectureCase(architecture)} => @as({ZigType(info.Fields[0].Type)}, {field.DefaultValue}),\n";
                                    }
                                }
                            } else {
                                foreach (var info in list) {
                                    var rename = (name != "VIRTUAL_KEY" && info.Fields.Skip(1).Any(field => _names[field.Name] > 1));
                                    foreach (var field in info.Fields.Skip(1)) {
                                        constants.Add(rename ? $"{name}_{field.Name}" : field.Name, $": {ZigType(info.Fields[0].Type)} = {field.DefaultValue}");
                                    }
                                }
                            }
                            break;
                        }
                        default: {
                            if (list[0].Attributes.ContainsKey("NativeTypedefAttribute") || list[0].Attributes.ContainsKey("MetadataTypedefAttribute")) {
                                if (name != "PSTR" && name != "PWSTR") {
                                    typedefs[name] = ZigType(list[0].Fields[0].Type);
                                }
                                break;
                            }

                            if (list[0].Attributes.TryGetValue("GuidAttribute", out var attribute)) {
                                if (list[0].Fields.Length == 0) {
                                    constants.Add(name, $": GUID = {ZigGuid(attribute.FixedArguments)}");
                                    break;
                                }
                            }

                            var value = "";
                            if (list.All(info => info.Attributes.ContainsKey("SupportedArchitectureAttribute"))) {
                                value += "switch (arch) {\n";
                                foreach (var info in list) {
                                    var architecture = (Architecture)info.Attributes["SupportedArchitectureAttribute"].FixedArguments[0];
                                    value += $"    {ArchitectureCase(architecture)} => ";
                                    value += GenerateType(info, 1);
                                    value += ",\n";
                                }
                                value += $$"""
                                        else => extern struct {},
                                    }
                                    """;
                                types.Add(name, value);
                            } else {
                                var info = list.Single();
                                value += GenerateType(info);
                                types.Add(_names[name] > 1 ? $"{ns.Substring(ns.LastIndexOf('.') + 1)}_{name}" : name, value);
                            }
                            break;
                        }
                    }
                }
            }
        }

        foreach (var (name, value) in functions.ToList()) {
            if (value.Contains("switch (arch)")) {
                if (s_methodAliases32.TryGetValue(name, out var alias)) {
                    functions[name] += $"    .x86, .thumb => {alias},\n";
                }
                functions[name] += """
                        else => {},
                    };
                    """;
            }
        }

        foreach (var (name, value) in constants.ToList()) {
            if (value.Contains("switch (arch)")) {
                constants[name] += """
                        else => {},
                    }
                    """;
            }
        }

        src.WriteLine("""
            // Copyright (c) Microsoft Corporation
            //
            // Permission is hereby granted, free of charge, to any person obtaining a copy
            // of this software and associated documentation files (the "Software"), to deal
            // in the Software without restriction, including without limitation the rights
            // to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
            // copies of the Software, and to permit persons to whom the Software is
            // furnished to do so, subject to the following conditions:
            //
            // The above copyright notice and this permission notice shall be included in all
            // copies or substantial portions of the Software.
            //
            // THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
            // IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
            // FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
            // AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
            // LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
            // OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
            // SOFTWARE.
            const std = @import("std");
            const arch = @import("builtin").cpu.arch;
            pub const GUID = std.os.windows.GUID;
            pub const L = std.unicode.utf8ToUtf16LeStringLiteral;
            """);

        test.WriteLine("""
            const w = @import("win32.zig");
            test "test" {
            """);

        foreach (var (name, value) in typedefs) {
            src.WriteLine($"pub const {name} = {value};");
            test.WriteLine($"    _ = w.{name};");
        }

        foreach (var (name, value) in types) {
            src.WriteLine($"pub const {name} = {value};");
            test.WriteLine($"    _ = w.{name};");
        }

        foreach (var (name, value) in interfaces) {
            src.WriteLine($$"""
                pub const {{name}} = extern struct {
                    lpVtbl: *const Vtbl,
                    pub const Vtbl = extern struct {
                {{value}}
                };
                """);
            test.WriteLine($"    _ = w.{name};");
        }

        foreach (var (name, value) in functions) {
            src.WriteLine($"pub {value}");
            test.WriteLine($"    _ = w.{name};");
        }

        foreach (var (name, value) in constants) {
            src.WriteLine($"pub const {name}{value};");
            test.WriteLine($"    _ = w.{name};");
        }

        test.WriteLine("}");
    }

    string GenerateType(Metadata.TypeInfo info, int indent = 0) {
        if (info.Attributes.TryGetValue("UnmanagedFunctionPointerAttribute", out var attribute)) {
            var method = info.Methods.Skip(1).Single();
            return $"?*const fn ({GenerateMethodSignature(method, (CallingConvention)attribute.FixedArguments[0])}";
        }

        var keyword = info.TypeAttributes.HasFlag(TypeAttributes.ExplicitLayout) ? "union" : "struct";
        var result = $"extern {keyword} {{";
        indent++;

        var align = info.Layout.PackingSize == 0 ? "" : $" align({info.Layout.PackingSize})";

        foreach (var field in info.Fields) {
            var type = ResolveType(field.Type);
            result += $"\n{Indent(indent)}{ZigName(field.Name)}: ";
            if (info.NestedTypes.TryGetValue(type.Name, out var nested)) {
                result += GenerateType(nested, indent);
            } else {
                result += ZigType(type, field.Attributes.ContainsKey("ConstAttribute"));
            }
            result += $"{align},";
        }

        indent--;
        if (info.Fields.Length > 0) {
            result += $"\n{Indent(indent)}";
        }
        result += "}";

        return result;
    }

    string GenerateMethodSignature(Metadata.MethodInfo method, CallingConvention callingConvention, string prefix = "", HashSet<string>? methodNames = null) {
        var result = "";

        var resultPointer = false;
        if (callingConvention == CallingConvention.ThisCall) {
            var returnType = ResolveType(method.Signature.ReturnType, true);
            resultPointer = !TypeIsPrimitive(returnType);
            if (resultPointer) {
                result += $", result: *{ZigType(returnType)}";
            }
        }

        var parameters = method.Parameters.Where(parameter => parameter.Name.Length > 0);
        var hasNames = (methodNames != null || parameters.Any(parameter => !parameter.Name.StartsWith("param")));
        foreach (var (parameter, type) in parameters.Zip(method.Signature.ParameterTypes)) {
            result += prefix;
            if (hasNames) {
                if (methodNames != null && (_names.ContainsKey(parameter.Name) || methodNames.Contains(parameter.Name))) {
                    result += $"{parameter.Name}_";
                } else {
                    result += ZigName(parameter.Name, (methodNames != null));
                }
                result += ": ";
            }
            result += ZigType(ResolveType(type), parameter.Attributes.ContainsKey("ConstAttribute"));
            prefix = ", ";
        }
        result += ") ";

        if (callingConvention != 0) {
            var callconv = callingConvention switch {
                CallingConvention.Winapi or CallingConvention.ThisCall => "winapi",
                CallingConvention.Cdecl => "c",
            };
            result += $"callconv(.{callconv}) ";
        }

        if (method.Attributes.ContainsKey("DoesNotReturnAttribute")) {
            result += "noreturn";
        } else if (resultPointer) {
            result += "void";
        } else {
            result += ZigType(ResolveType(method.Signature.ReturnType));
        }

        return result;
    }

    string FormatConstant(string value, MetadataType type) {
        type = ResolveType(type, true);
        if (type.Pointers > 0 || type.Name == "UIntPtr") {
            if (value[0] == '-') {
                value = $"@bitCast(@as(isize, {value}))";
                if (type.Pointers > 0) {
                    value = $"@as(usize, {value})";
                }
            }
        }
        if (type.Pointers > 0 && type.Name == "Void") {
            value = $"@ptrFromInt({value})";
        }
        return value;
    }

    MetadataType ResolveType(MetadataType type, bool typedef = false) {
        if (type.Namespace != null && _metadata.Namespaces.ContainsKey(type.Namespace)) {
            var info = _metadata.Namespaces[type.Namespace][type.Name][0];
            if (info.BaseType == "Enum" || type.Name == "PSTR" || type.Name == "PWSTR" || (typedef && (info.Attributes.ContainsKey("NativeTypedefAttribute") || info.Attributes.ContainsKey("MetadataTypedefAttribute")))) {
                var fieldInfo = info.Fields[0].Type;
                var result = new MetadataType(fieldInfo.Namespace, fieldInfo.Name);
                result.ArrayShape = type.ArrayShape;
                result.Pointers = type.Pointers + fieldInfo.Pointers;
                return result;
            }
        }
        return type;
    }

    bool TypeIsPrimitive(MetadataType type) {
        return type.Pointers > 0 || _interfaceNames.Contains(type.Name) || type.Name switch {
            "Void" or "Boolean" or "Char" or "SByte" or "Byte" or "Int16" or "UInt16" or "Int32" or "UInt32" or "Int64" or "UInt64" or "Single" or "Double" or "IntPtr" or "UIntPtr" => true,
            _ => false,
        };
    }

    string ZigType(MetadataType type, bool constant = false) {
        var result = "";
        var pointers = type.Pointers;
        if (_interfaceNames.Contains(type.Name)) {
            pointers++;
        }
        if (type.ArrayShape.Rank > 0) {
            result += $"[{type.ArrayShape.Sizes[0]}]";
        }
        for (int i = 1; i <= pointers; i++) {
            result += (type.Name == "Void" && i == pointers ? "?*" : "[*c]");
        }
        if (type.Namespace != null && _names.TryGetValue(type.Name, out var count)) {
            if (count > 1) {
                result += $"{type.Namespace.Substring(type.Namespace.LastIndexOf('.') + 1)}_";
            }
        }
        if (constant && pointers > 0) {
            result += "const ";
        }
        if (type.Name == "Void" && pointers > 0) {
            result += "anyopaque";
        } else {
            result += type.Name switch {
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
                _ => type.Name,
            };
        }
        return result;
    }

    static string ZigName(string name, bool body = false) {
        if (body) {
            if (name == "type" || (name.Length > 1 && name[0] == 'i' && name.Skip(1).All(char.IsDigit))) {
                return $"@\"{name}\"";
            }
        }
        return name switch {
            "opaque" or "defer" or "align" or "error" or "callconv" or "var" or "resume" or "suspend" or "fn" => $"@\"{name}\"",
            _ => name,
        };
    }

    static string ZigGuid(object[] guid) {
        return $".{{ .Data1 = {guid[0]}, .Data2 = {guid[1]}, .Data3 = {guid[2]}, .Data4 = .{{ {guid[3]}, {guid[4]}, {guid[5]}, {guid[6]}, {guid[7]}, {guid[8]}, {guid[9]}, {guid[10]} }} }}";
    }

    static string ArchitectureCase(Architecture architecture) {
        var value = "";
        var prefix = "";
        foreach (var flag in Enum.GetValues<Architecture>()) {
            if (architecture.HasFlag(flag)) {
                value += $"{prefix}.{flag}";
                prefix = ", ";
            }
        }
        return value;
    }

    static string Indent(int indent) {
        return new(' ', indent * 4);
    }

    enum Architecture {
        x86 = 1,
        x86_64 = 2,
        aarch64 = 4,
    }

    static readonly Dictionary<string, string> s_methodAliases32 = new() {
        { "GetClassLongPtrA", "GetClassLongA" },
        { "GetClassLongPtrW", "GetClassLongW" },
        { "GetWindowLongPtrA", "GetWindowLongA" },
        { "GetWindowLongPtrW", "GetWindowLongW" },
        { "SetClassLongPtrA", "SetClassLongA" },
        { "SetClassLongPtrW", "SetClassLongW" },
        { "SetWindowLongPtrA", "SetWindowLongA" },
        { "SetWindowLongPtrW", "SetWindowLongW" },
    };

    static readonly HashSet<string> s_missingModules = [
        "amsi",
        "api-ms-win-appmodel-runtime-l1-1-6",
        "api-ms-win-appmodel-runtime-l1-1-7",
        "api-ms-win-core-apiquery-l2-1-1",
        "api-ms-win-core-ioring-l1-1-0",
        "api-ms-win-core-marshal-l1-1-0",
        "api-ms-win-core-memory-l1-1-8",
        "api-ms-win-core-memory-l1-1-9",
        "api-ms-win-core-psm-appnotify-l1-1-1",
        "api-ms-win-dx-d3dkmt-l1-1-0",
        "api-ms-win-gaming-experience-l1-1-0",
        "api-ms-win-mm-misc-l1-1-1",
        "api-ms-win-service-core-l1-1-5",
        "api-ms-win-wsl-api-l1-1-0",
        "bcp47mrm",
        "bindfltapi",
        "certadm",
        "certpoleng",
        "chakra",
        "cldapi",
        "d3d10_1",
        "d3dcsx",
        "dbgmodel",
        "deviceaccess",
        "dflayout",
        "dmprocessxmlfiltered",
        "drt",
        "drtprov",
        "drttransport",
        "dxcompiler",
        "efswrt",
        "fhsvcctl",
        "firewallapi",
        "fxsutility",
        "gameinput",
        "hhctrl",
        "icuin",
        "icuuc",
        "ieframe",
        "infocardapi",
        "isolatedwindowsenvironmentutils",
        "kernelbase",
        "keycredmgr",
        "ksproxy",
        "licenseprotection",
        "magnification",
        "mdmlocalmanagement",
        "mdmregistration",
        "mfsrcsnk",
        "mrmsupport",
        "mscoree",
        "msdelta",
        "mspatchc",
        "netsh",
        "ntdllk",
        "ondemandconnroutehelper",
        "opmxbox",
        "peerdist",
        "projectedfslib",
        "rpcproxy",
        "rtworkq",
        "sas",
        "sechost",
        "sensorsutilsv2",
        "srpapi",
        "tokenbinding",
        "ualapi",
        "vertdll",
        "vmdevicehost",
        "vmsavedstatedumpprovider",
        "wcmapi",
        "wdsbp",
        "wdsmc",
        "wdspxe",
        "winbio",
        "windows.media.mediacontrol",
        "windows.ui.xaml",
        "windows.ui",
        "winml",
        "wldp",
        "wmvcore",
        "wnvapi",
        "wsclient",
        "wsnmp32",
        "xolehlp",
        "xpsprint",
    ];
}
