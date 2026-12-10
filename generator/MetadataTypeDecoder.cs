using System.Collections.Immutable;
using System.Reflection.Metadata;

namespace ZigWin32;

class MetadataTypeDecoder : ISignatureTypeProvider<MetadataType, object?> {
    public MetadataType GetArrayType(MetadataType elementType, ArrayShape shape) {
        elementType.ArrayShape = shape;
        return elementType;
    }

    public MetadataType GetPointerType(MetadataType elementType) {
        elementType.Pointers++;
        return elementType;
    }

    public MetadataType GetPrimitiveType(PrimitiveTypeCode typeCode) => new(null, typeCode.ToString());

    public MetadataType GetTypeFromDefinition(MetadataReader reader, TypeDefinitionHandle handle, byte rawTypeKind) {
        var type = reader.GetTypeDefinition(handle);
        var ns = reader.GetString(type.Namespace);
        var name = reader.GetString(type.Name);
        return new(ns, name);
    }

    public MetadataType GetTypeFromReference(MetadataReader reader, TypeReferenceHandle handle, byte rawTypeKind) {
        var type = reader.GetTypeReference(handle);
        var ns = reader.GetString(type.Namespace);
        var name = reader.GetString(type.Name);
        return new(ns, name);
    }

    public MetadataType GetByReferenceType(MetadataType elementType) => throw new NotImplementedException();
    public MetadataType GetFunctionPointerType(MethodSignature<MetadataType> signature) => throw new NotImplementedException();
    public MetadataType GetGenericInstantiation(MetadataType genericType, ImmutableArray<MetadataType> typeArguments) => throw new NotImplementedException();
    public MetadataType GetGenericMethodParameter(object? genericContext, int index) => throw new NotImplementedException();
    public MetadataType GetGenericTypeParameter(object? genericContext, int index) => throw new NotImplementedException();
    public MetadataType GetModifiedType(MetadataType modifier, MetadataType unmodifiedType, bool isRequired) => throw new NotImplementedException();
    public MetadataType GetPinnedType(MetadataType elementType) => throw new NotImplementedException();
    public MetadataType GetSZArrayType(MetadataType elementType) => throw new NotImplementedException();
    public MetadataType GetTypeFromSpecification(MetadataReader reader, object? genericContext, TypeSpecificationHandle handle, byte rawTypeKind) => throw new NotImplementedException();
}
