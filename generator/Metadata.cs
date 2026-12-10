using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.PortableExecutable;

namespace ZigWin32;

class Metadata {
    static readonly MetadataTypeDecoder s_typeDecoder = new();

    public Dictionary<string, Dictionary<string, List<TypeInfo>>> Namespaces = [];

    public void Add(string path) {
        var file = File.OpenRead(path);
        var pe = new PEReader(file);
        var reader = pe.GetMetadataReader();

        foreach (var type in reader.TypeDefinitions.Select(reader.GetTypeDefinition)) {
            if (!type.Namespace.IsNil) {
                var ns = reader.GetString(type.Namespace);
                var name = reader.GetString(type.Name);
                Namespaces.TryAdd(ns, []);
                Namespaces[ns].TryAdd(name, []);
                var info = new TypeInfo(reader, type);
                Namespaces[ns][name].Add(info);
            }
        }
    }

    public class TypeInfo {
        public readonly FieldInfo[] Fields;
        public readonly MethodInfo[] Methods;
        public readonly Dictionary<string, TypeInfo> NestedTypes;
        public readonly TypeLayout Layout;
        public readonly TypeAttributes TypeAttributes;
        public readonly Attributes Attributes;
        public readonly string? BaseType;
        public readonly Tuple<string, string>? Parent;

        public TypeInfo(MetadataReader reader, TypeDefinition type) {
            Fields = type.GetFields().Select(reader.GetFieldDefinition).Select(field => new FieldInfo(reader, field)).ToArray();
            Methods = type.GetMethods().Select(reader.GetMethodDefinition).Select(method => new MethodInfo(reader, method)).ToArray();
            NestedTypes = type.GetNestedTypes().Select(reader.GetTypeDefinition).Select(nested => (reader.GetString(nested.Name), new TypeInfo(reader, nested))).ToDictionary();
            Layout = type.GetLayout();
            TypeAttributes = type.Attributes;
            Attributes = new(reader, type.GetCustomAttributes());

            if (!type.BaseType.IsNil) {
                BaseType = reader.GetString(reader.GetTypeReference((TypeReferenceHandle)type.BaseType).Name);
            }

            var implementation = type.GetInterfaceImplementations().SingleOrDefault();
            if (!implementation.IsNil) {
                var entity = reader.GetInterfaceImplementation(implementation).Interface;
                var reference = reader.GetTypeReference((TypeReferenceHandle)entity);
                Parent = new(reader.GetString(reference.Namespace), reader.GetString(reference.Name));
            }
        }
    }

    public class FieldInfo {
        public readonly string Name;
        public readonly MetadataType Type;
        public readonly Attributes Attributes;
        public readonly object? DefaultValue;

        public FieldInfo(MetadataReader reader, FieldDefinition field) {
            Name = reader.GetString(field.Name);
            Type = field.DecodeSignature(s_typeDecoder, null);
            Attributes = new Attributes(reader, field.GetCustomAttributes());

            var defaultValue = field.GetDefaultValue();
            if (!defaultValue.IsNil) {
                var constant = reader.GetConstant(defaultValue);
                var blobReader = reader.GetBlobReader(constant.Value);
                DefaultValue = blobReader.ReadConstant(constant.TypeCode);
            }
        }
    }

    public class MethodInfo {
        public readonly string Name;
        public readonly MethodSignature<MetadataType> Signature;
        public readonly ParameterInfo[] Parameters;
        public readonly Attributes Attributes;
        public readonly MethodImportAttributes ImportAttributes;
        public readonly string? Module;

        public MethodInfo(MetadataReader reader, MethodDefinition method) {
            Name = reader.GetString(method.Name);
            Signature = method.DecodeSignature(s_typeDecoder, null);
            Parameters = method.GetParameters().Select(reader.GetParameter).Select(parameter => new ParameterInfo(reader, parameter)).ToArray();
            Attributes = new Attributes(reader, method.GetCustomAttributes());

            var import = method.GetImport();
            if (!import.Module.IsNil) {
                Module = reader.GetString(reader.GetModuleReference(import.Module).Name);
            }
            ImportAttributes = import.Attributes;
        }
    }

    public class ParameterInfo {
        public readonly string Name;
        public readonly Attributes Attributes;

        public ParameterInfo(MetadataReader reader, Parameter parameter) {
            Name = reader.GetString(parameter.Name);
            Attributes = new Attributes(reader, parameter.GetCustomAttributes());
        }
    }
}
