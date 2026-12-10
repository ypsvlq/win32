using System.Reflection.Metadata;

namespace ZigWin32;

class AttributeDecoder : ICustomAttributeTypeProvider<PrimitiveTypeCode> {
    public PrimitiveTypeCode GetPrimitiveType(PrimitiveTypeCode typeCode) => typeCode;

    public PrimitiveTypeCode GetTypeFromReference(MetadataReader reader, TypeReferenceHandle handle, byte rawTypeKind) {
        var type = reader.GetTypeReference(handle);
        var name = reader.GetString(type.Name);
        return name switch {
            "CallingConvention" or "Architecture" or "AttributeTargets" => PrimitiveTypeCode.Int32,
        };
    }

    public PrimitiveTypeCode GetUnderlyingEnumType(PrimitiveTypeCode type) => type;

    public bool IsSystemType(PrimitiveTypeCode type) => false;

    public PrimitiveTypeCode GetSystemType() => throw new NotImplementedException();
    public PrimitiveTypeCode GetSZArrayType(PrimitiveTypeCode elementType) => throw new NotImplementedException();
    public PrimitiveTypeCode GetTypeFromDefinition(MetadataReader reader, TypeDefinitionHandle handle, byte rawTypeKind) => throw new NotImplementedException();
    public PrimitiveTypeCode GetTypeFromSerializedName(string name) => throw new NotImplementedException();
}
