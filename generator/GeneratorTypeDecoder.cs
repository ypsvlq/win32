using System.Collections.Immutable;
using System.Reflection.Metadata;

namespace ZigWin32;

interface IGenericContext { }

class GeneratorTypeDecoder : ISignatureTypeProvider<GeneratorType, IGenericContext?> {
    public GeneratorType GetArrayType(GeneratorType elementType, ArrayShape shape) {
        elementType.ArrayShape = shape;
        return elementType;
    }

    public GeneratorType GetPointerType(GeneratorType elementType) {
        elementType.Pointers++;
        return elementType;
    }

    public GeneratorType GetPrimitiveType(PrimitiveTypeCode typeCode) => new(null, Enum.GetName<PrimitiveTypeCode>(typeCode)!);

    public GeneratorType GetTypeFromDefinition(MetadataReader reader, TypeDefinitionHandle handle, byte rawTypeKind) {
        var type = reader.GetTypeDefinition(handle);
        var ns = reader.GetString(type.Namespace);
        var name = reader.GetString(type.Name);
        return new(ns, name);
    }

    public GeneratorType GetTypeFromReference(MetadataReader reader, TypeReferenceHandle handle, byte rawTypeKind) {
        var type = reader.GetTypeReference(handle);
        var ns = reader.GetString(type.Namespace);
        var name = reader.GetString(type.Name);
        return new(ns, name);
    }

    public GeneratorType GetByReferenceType(GeneratorType elementType) => throw new NotImplementedException();
    public GeneratorType GetFunctionPointerType(MethodSignature<GeneratorType> signature) => throw new NotImplementedException();
    public GeneratorType GetGenericInstantiation(GeneratorType genericType, ImmutableArray<GeneratorType> typeArguments) => throw new NotImplementedException();
    public GeneratorType GetGenericMethodParameter(IGenericContext? genericContext, int index) => throw new NotImplementedException();
    public GeneratorType GetGenericTypeParameter(IGenericContext? genericContext, int index) => throw new NotImplementedException();
    public GeneratorType GetModifiedType(GeneratorType modifier, GeneratorType unmodifiedType, bool isRequired) => throw new NotImplementedException();
    public GeneratorType GetPinnedType(GeneratorType elementType) => throw new NotImplementedException();
    public GeneratorType GetSZArrayType(GeneratorType elementType) => throw new NotImplementedException();
    public GeneratorType GetTypeFromSpecification(MetadataReader reader, IGenericContext? genericContext, TypeSpecificationHandle handle, byte rawTypeKind) => throw new NotImplementedException();
}
