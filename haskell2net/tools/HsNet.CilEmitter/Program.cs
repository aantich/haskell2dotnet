using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.Metadata.Ecma335;
using System.Reflection.PortableExecutable;
using System.Security.Cryptography;
using System.Text.Json;

return args switch
{
    ["emit", var modelPath, var outputPath] => Emit(modelPath, outputPath),
    ["inspect", var assemblyPath] => Inspect(assemblyPath),
    _ => Usage()
};

static int Usage()
{
    Console.Error.WriteLine("usage: HsNet.CilEmitter emit MODEL.json OUTPUT | inspect ASSEMBLY");
    return 2;
}

static int Emit(string modelPath, string outputPath)
{
    byte[] modelBytes = File.ReadAllBytes(modelPath);
    using JsonDocument document = JsonDocument.Parse(modelBytes);
    byte[] image = new CilEmitter(document.RootElement, modelBytes).Emit();
    Directory.CreateDirectory(Path.GetDirectoryName(Path.GetFullPath(outputPath))!);
    File.WriteAllBytes(outputPath, image);
    return 0;
}

static int Inspect(string assemblyPath)
{
    using FileStream stream = File.OpenRead(assemblyPath);
    using var peReader = new PEReader(stream);
    MetadataReader reader = peReader.GetMetadataReader();
    AssemblyDefinition assembly = reader.GetAssemblyDefinition();
    var types = reader.TypeDefinitions
        .Select(handle => reader.GetTypeDefinition(handle))
        .Select(type => new
        {
            Namespace = reader.GetString(type.Namespace),
            Name = reader.GetString(type.Name),
            Methods = type.GetMethods().Select(handle => reader.GetString(reader.GetMethodDefinition(handle).Name)).ToArray(),
            Fields = type.GetFields().Select(handle => reader.GetString(reader.GetFieldDefinition(handle).Name)).ToArray()
        })
        .Where(type => type.Name != "<Module>")
        .ToArray();
    Console.WriteLine(JsonSerializer.Serialize(new
    {
        Assembly = reader.GetString(assembly.Name),
        EntryPointToken = peReader.PEHeaders.CorHeader?.EntryPointTokenOrRelativeVirtualAddress ?? 0,
        Types = types
    }));
    return 0;
}

sealed class CilEmitter
{
    private readonly JsonElement _assembly;
    private readonly byte[] _modelBytes;
    private readonly MetadataBuilder _metadata = new();
    private readonly BlobBuilder _ilStream = new();
    private readonly Dictionary<string, AssemblyReferenceHandle> _assemblyRefs = new(StringComparer.Ordinal);
    private readonly Dictionary<string, TypeReferenceHandle> _typeRefs = new(StringComparer.Ordinal);
    private readonly Dictionary<string, MemberReferenceHandle> _memberRefs = new(StringComparer.Ordinal);
    private readonly Dictionary<string, MethodDefinitionHandle> _methodDefs = new(StringComparer.Ordinal);
    private readonly Dictionary<string, TypeDefinitionHandle> _typeDefs = new(StringComparer.Ordinal);

    public CilEmitter(JsonElement assembly, byte[] modelBytes)
    {
        _assembly = assembly;
        _modelBytes = modelBytes;
    }

    public byte[] Emit()
    {
        Guid mvid = new(SHA256.HashData(_modelBytes).AsSpan(0, 16));
        _metadata.AddModule(0, S(_assembly.String("moduleName")), _metadata.GetOrAddGuid(mvid), default, default);
        _metadata.AddAssembly(
            S(_assembly.String("name")),
            _assembly.Version("version"),
            default,
            default,
            (AssemblyFlags)0,
            AssemblyHashAlgorithm.Sha256);

        JsonElement[] types = _assembly.Array("types")
            .OrderBy(type => type.String("namespace"), StringComparer.Ordinal)
            .ThenBy(type => type.String("name"), StringComparer.Ordinal)
            .ToArray();

        CollectReferences(types);
        AddAssemblyReferences();
        AddTypeReferences();
        AddMemberReferences();
        PlanDefinitionHandles(types);
        AddFields(types);
        MethodDefinitionHandle entryPoint = AddMethods(types);
        AddTypeDefinitions(types);
        AddTypeMetadata(types);

        var root = new MetadataRootBuilder(_metadata);
        var peBuilder = new ManagedPEBuilder(
            _assembly.String("kind") == "console" ? PEHeaderBuilder.CreateExecutableHeader() : PEHeaderBuilder.CreateLibraryHeader(),
            root,
            _ilStream,
            entryPoint: entryPoint,
            flags: CorFlags.ILOnly,
            deterministicIdProvider: DeterministicId);
        var image = new BlobBuilder();
        peBuilder.Serialize(image);
        return image.ToArray();
    }

    private void CollectReferences(JsonElement[] types)
    {
        foreach (JsonElement reference in _assembly.Array("references"))
            RememberAssembly(reference);

        Walk(_assembly, element =>
        {
            if (IsTypeRef(element))
                RememberType(element);
            if (element.ValueKind == JsonValueKind.Object && element.TryGetProperty("declaringType", out _) && element.TryGetProperty("signature", out _))
                _memberRefs.TryAdd(MethodKey(element), default);
            if (element.ValueKind == JsonValueKind.Object && element.TryGetProperty("op", out JsonElement op) && op.GetString() == "newarr")
                RememberTokenType(element.Required("type"));
        });
    }

    private void AddAssemblyReferences()
    {
        foreach ((string key, JsonElement reference) in ReferencedAssemblies().OrderBy(pair => pair.Key, StringComparer.Ordinal))
        {
            byte[] token = reference.OptionalString("publicKeyToken") is { } text ? Convert.FromHexString(text) : [];
            _assemblyRefs[key] = _metadata.AddAssemblyReference(
                S(reference.String("name")), reference.Version("version"), default,
                token.Length == 0 ? default : _metadata.GetOrAddBlob(token), (AssemblyFlags)0, default);
        }
    }

    private readonly Dictionary<string, JsonElement> _assemblyModels = new(StringComparer.Ordinal);
    private readonly Dictionary<string, JsonElement> _typeModels = new(StringComparer.Ordinal);
    private readonly Dictionary<string, JsonElement> _methodModels = new(StringComparer.Ordinal);

    private IEnumerable<KeyValuePair<string, JsonElement>> ReferencedAssemblies() => _assemblyModels;

    private void RememberAssembly(JsonElement reference)
    {
        _assemblyModels.TryAdd(AssemblyKey(reference), reference);
    }

    private void RememberType(JsonElement typeRef)
    {
        JsonElement assembly = typeRef.Required("assembly");
        RememberAssembly(assembly);
        _typeModels.TryAdd(TypeKey(typeRef), typeRef);
    }

    private void RememberTokenType(JsonElement type)
    {
        if (type.String("kind") == "named")
        {
            RememberType(type.Required("type"));
            return;
        }

        (string ns, string name) = type.String("kind") switch
        {
            "bool" => ("System", "Boolean"),
            "char" => ("System", "Char"),
            "int32" => ("System", "Int32"),
            "int64" => ("System", "Int64"),
            "native-int" => ("System", "IntPtr"),
            "float32" => ("System", "Single"),
            "float64" => ("System", "Double"),
            "string" => ("System", "String"),
            "object" => ("System", "Object"),
            _ => throw new InvalidDataException($"type cannot be used as a metadata token: {type.GetRawText()}")
        };
        JsonElement runtime = _assembly.Array("references").First(reference => reference.String("name") == "System.Runtime");
        using JsonDocument synthetic = JsonDocument.Parse(JsonSerializer.Serialize(new { assembly = JsonSerializer.Deserialize<object>(runtime), @namespace = ns, name }));
        RememberType(synthetic.RootElement.Clone());
    }

    private void AddTypeReferences()
    {
        foreach ((string key, JsonElement typeRef) in _typeModels.OrderBy(pair => pair.Key, StringComparer.Ordinal))
        {
            EntityHandle scope = _assemblyRefs[AssemblyKey(typeRef.Required("assembly"))];
            _typeRefs[key] = _metadata.AddTypeReference(scope, S(typeRef.String("namespace")), S(typeRef.String("name")));
        }
    }

    private void AddMemberReferences()
    {
        Walk(_assembly, element =>
        {
            if (element.ValueKind == JsonValueKind.Object && element.TryGetProperty("declaringType", out _) && element.TryGetProperty("signature", out _))
                _methodModels.TryAdd(MethodKey(element), element);
        });
        foreach ((string key, JsonElement method) in _methodModels.OrderBy(pair => pair.Key, StringComparer.Ordinal))
        {
            EntityHandle parent = TypeHandle(method.Required("declaringType"));
            BlobHandle signature = MethodSignature(method.Required("signature"));
            _memberRefs[key] = _metadata.AddMemberReference(parent, S(method.String("name")), signature);
        }
    }

    private void PlanDefinitionHandles(JsonElement[] types)
    {
        int typeRow = 2;
        int methodRow = 1;
        foreach (JsonElement type in types)
        {
            _typeDefs[DefinedTypeKey(type)] = MetadataTokens.TypeDefinitionHandle(typeRow++);
            foreach (JsonElement method in SortedMethods(type))
                _methodDefs[DefinedMethodKey(type, method)] = MetadataTokens.MethodDefinitionHandle(methodRow++);
        }
    }

    private void AddFields(JsonElement[] types)
    {
        foreach (JsonElement type in types)
        foreach (JsonElement field in SortedFields(type))
        {
            FieldAttributes attributes = field.Bool("public") ? FieldAttributes.Public : FieldAttributes.Private;
            if (field.Bool("static")) attributes |= FieldAttributes.Static;
            var blob = new BlobBuilder();
            EncodeType(new BlobEncoder(blob).FieldSignature(), field.Required("type"));
            _metadata.AddFieldDefinition(attributes, S(field.String("name")), _metadata.GetOrAddBlob(blob));
        }
    }

    private MethodDefinitionHandle AddMethods(JsonElement[] types)
    {
        var bodyEncoder = new MethodBodyStreamEncoder(_ilStream);
        MethodDefinitionHandle entryPoint = default;
        foreach (JsonElement type in types)
        foreach (JsonElement method in SortedMethods(type))
        {
            int bodyOffset = EmitMethodBody(bodyEncoder, method);
            ParameterHandle parameterList = MetadataTokens.ParameterHandle(_metadata.GetRowCount(TableIndex.Param) + 1);
            int sequence = 1;
            foreach (JsonElement parameter in method.Array("parameters"))
                _metadata.AddParameter(ParameterAttributes.None, S(parameter.String("name")), sequence++);

            MethodAttributes attributes = Visibility(method.String("visibility"));
            attributes |= MethodAttributes.HideBySig;
            if (method.Bool("static")) attributes |= MethodAttributes.Static;
            MethodDefinitionHandle actual = _metadata.AddMethodDefinition(
                attributes, MethodImplAttributes.IL | MethodImplAttributes.Managed,
                S(method.String("name")), DefinitionSignature(method), bodyOffset, parameterList);
            MethodDefinitionHandle planned = _methodDefs[DefinedMethodKey(type, method)];
            if (actual != planned) throw new InvalidDataException("method definition ordering changed during emission");
            if (method.Bool("entryPoint")) entryPoint = actual;
        }
        return entryPoint;
    }

    private int EmitMethodBody(MethodBodyStreamEncoder bodyEncoder, JsonElement method)
    {
        var code = new BlobBuilder();
        var flow = new ControlFlowBuilder();
        var encoder = new InstructionEncoder(code, flow);
        var labels = method.Array("instructions")
            .Where(instruction => instruction.String("op") == "label")
            .Select(instruction => instruction.String("label"))
            .Distinct(StringComparer.Ordinal)
            .ToDictionary(label => label, _ => encoder.DefineLabel(), StringComparer.Ordinal);

        foreach (JsonElement instruction in method.Array("instructions"))
            EmitInstruction(encoder, labels, instruction);
        foreach (JsonElement region in method.Array("exceptionRegions"))
        {
            LabelHandle tryStart = labels[region.String("tryStart")];
            LabelHandle tryEnd = labels[region.String("tryEnd")];
            LabelHandle handlerStart = labels[region.String("handlerStart")];
            LabelHandle handlerEnd = labels[region.String("handlerEnd")];
            if (region.String("kind") == "catch")
                flow.AddCatchRegion(tryStart, tryEnd, handlerStart, handlerEnd, TypeHandle(region.Required("catchType")));
            else
                flow.AddFinallyRegion(tryStart, tryEnd, handlerStart, handlerEnd);
        }

        StandaloneSignatureHandle locals = default;
        JsonElement[] localModels = method.Array("locals").ToArray();
        if (localModels.Length > 0)
        {
            var blob = new BlobBuilder();
            LocalVariablesEncoder localsEncoder = new BlobEncoder(blob).LocalVariableSignature(localModels.Length);
            foreach (JsonElement local in localModels)
                EncodeLocal(localsEncoder.AddVariable(), local.Required("type"));
            locals = _metadata.AddStandaloneSignature(_metadata.GetOrAddBlob(blob));
        }
        MethodBodyAttributes attributes = method.Bool("initLocals") ? MethodBodyAttributes.InitLocals : MethodBodyAttributes.None;
        return bodyEncoder.AddMethodBody(encoder, method.Int("maxStack"), locals, attributes);
    }

    private void EmitInstruction(InstructionEncoder encoder, Dictionary<string, LabelHandle> labels, JsonElement instruction)
    {
        string op = instruction.String("op");
        switch (op)
        {
            case "label": encoder.MarkLabel(labels[instruction.String("label")]); break;
            case "nop": encoder.OpCode(ILOpCode.Nop); break;
            case "ldnull": encoder.OpCode(ILOpCode.Ldnull); break;
            case "ldc.i4": encoder.LoadConstantI4(instruction.Int("value")); break;
            case "ldc.i8": encoder.LoadConstantI8(instruction.Required("value").GetInt64()); break;
            case "ldc.r4": encoder.LoadConstantR4(instruction.Required("value").GetSingle()); break;
            case "ldc.r8": encoder.LoadConstantR8(instruction.Required("value").GetDouble()); break;
            case "ldstr": encoder.LoadString(_metadata.GetOrAddUserString(instruction.String("value"))); break;
            case "ldarg": encoder.LoadArgument(instruction.Int("index")); break;
            case "starg": encoder.StoreArgument(instruction.Int("index")); break;
            case "ldloc": encoder.LoadLocal(instruction.Int("index")); break;
            case "stloc": encoder.StoreLocal(instruction.Int("index")); break;
            case "dup": encoder.OpCode(ILOpCode.Dup); break;
            case "pop": encoder.OpCode(ILOpCode.Pop); break;
            case "add": encoder.OpCode(ILOpCode.Add); break;
            case "sub": encoder.OpCode(ILOpCode.Sub); break;
            case "mul": encoder.OpCode(ILOpCode.Mul); break;
            case "div": encoder.OpCode(ILOpCode.Div); break;
            case "rem": encoder.OpCode(ILOpCode.Rem); break;
            case "ceq": encoder.OpCode(ILOpCode.Ceq); break;
            case "cgt": encoder.OpCode(ILOpCode.Cgt); break;
            case "clt": encoder.OpCode(ILOpCode.Clt); break;
            case "br": encoder.Branch(ILOpCode.Br, labels[instruction.String("label")]); break;
            case "brtrue": encoder.Branch(ILOpCode.Brtrue, labels[instruction.String("label")]); break;
            case "brfalse": encoder.Branch(ILOpCode.Brfalse, labels[instruction.String("label")]); break;
            case "switch":
                JsonElement[] targets = instruction.Array("labels").ToArray();
                SwitchInstructionEncoder switchEncoder = encoder.Switch(targets.Length);
                foreach (JsonElement target in targets) switchEncoder.Branch(labels[target.GetString()!]);
                break;
            case "call":
                JsonElement called = instruction.Required("method");
                if (instruction.Bool("virtual")) { encoder.OpCode(ILOpCode.Callvirt); encoder.Token(_memberRefs[MethodKey(called)]); }
                else encoder.Call(_memberRefs[MethodKey(called)]);
                break;
            case "newobj": encoder.OpCode(ILOpCode.Newobj); encoder.Token(_memberRefs[MethodKey(instruction.Required("method"))]); break;
            case "newarr": encoder.OpCode(ILOpCode.Newarr); encoder.Token(TypeToken(instruction.Required("type"))); break;
            case "ldlen": encoder.OpCode(ILOpCode.Ldlen); break;
            case "ldelem.i4": encoder.OpCode(ILOpCode.Ldelem_i4); break;
            case "stelem.i4": encoder.OpCode(ILOpCode.Stelem_i4); break;
            case "throw": encoder.OpCode(ILOpCode.Throw); break;
            case "leave": encoder.Branch(ILOpCode.Leave, labels[instruction.String("label")]); break;
            case "endfinally": encoder.OpCode(ILOpCode.Endfinally); break;
            case "ret": encoder.OpCode(ILOpCode.Ret); break;
            default: throw new InvalidDataException($"unsupported CIL opcode: {op}");
        }
    }

    private void AddTypeDefinitions(JsonElement[] types)
    {
        int fieldRow = 1;
        int methodRow = 1;
        _metadata.AddTypeDefinition(TypeAttributes.NotPublic, default, S("<Module>"), default,
            MetadataTokens.FieldDefinitionHandle(fieldRow), MetadataTokens.MethodDefinitionHandle(methodRow));
        foreach (JsonElement type in types)
        {
            TypeAttributes attributes = TypeAttributes.Class | TypeAttributes.BeforeFieldInit;
            attributes |= type.String("visibility") == "public" ? TypeAttributes.Public : TypeAttributes.NotPublic;
            if (type.Bool("abstract")) attributes |= TypeAttributes.Abstract;
            if (type.Bool("sealed")) attributes |= TypeAttributes.Sealed;
            EntityHandle baseType = type.Optional("baseType") is { } parent ? TypeHandle(parent) : default;
            TypeDefinitionHandle actual = _metadata.AddTypeDefinition(
                attributes, S(type.String("namespace")), S(type.String("name")), baseType,
                MetadataTokens.FieldDefinitionHandle(fieldRow), MetadataTokens.MethodDefinitionHandle(methodRow));
            if (actual != _typeDefs[DefinedTypeKey(type)]) throw new InvalidDataException("type definition ordering changed during emission");
            fieldRow += type.Array("fields").Count();
            methodRow += type.Array("methods").Count();
        }
    }

    private void AddTypeMetadata(JsonElement[] types)
    {
        int propertyRow = 1;
        int eventRow = 1;
        foreach (JsonElement type in types)
        {
            TypeDefinitionHandle owner = _typeDefs[DefinedTypeKey(type)];
            foreach (JsonElement iface in type.Array("interfaces"))
                _metadata.AddInterfaceImplementation(owner, TypeHandle(iface));
            AddGenericParameters(owner, type.Array("genericParameters"));

            JsonElement[] properties = type.Array("properties").OrderBy(value => value.String("name"), StringComparer.Ordinal).ToArray();
            if (properties.Length > 0) _metadata.AddPropertyMap(owner, MetadataTokens.PropertyDefinitionHandle(propertyRow));
            foreach (JsonElement property in properties)
            {
                PropertyDefinitionHandle handle = _metadata.AddProperty(PropertyAttributes.None, S(property.String("name")), PropertySignature(property));
                propertyRow++;
                AddSemantics(type, handle, property.OptionalString("getter"), MethodSemanticsAttributes.Getter);
                AddSemantics(type, handle, property.OptionalString("setter"), MethodSemanticsAttributes.Setter);
            }

            JsonElement[] events = type.Array("events").OrderBy(value => value.String("name"), StringComparer.Ordinal).ToArray();
            if (events.Length > 0) _metadata.AddEventMap(owner, MetadataTokens.EventDefinitionHandle(eventRow));
            foreach (JsonElement eventModel in events)
            {
                EventDefinitionHandle handle = _metadata.AddEvent(EventAttributes.None, S(eventModel.String("name")), TypeHandle(eventModel.Required("type")));
                eventRow++;
                AddSemantics(type, handle, eventModel.OptionalString("adder"), MethodSemanticsAttributes.Adder);
                AddSemantics(type, handle, eventModel.OptionalString("remover"), MethodSemanticsAttributes.Remover);
            }

            foreach (JsonElement method in SortedMethods(type))
                AddGenericParameters(_methodDefs[DefinedMethodKey(type, method)], method.Array("genericParameters"));
        }
    }

    private void AddSemantics(JsonElement type, EntityHandle association, string? name, MethodSemanticsAttributes semantics)
    {
        if (name is null) return;
        JsonElement method = SortedMethods(type).Single(candidate => candidate.String("name") == name);
        _metadata.AddMethodSemantics(association, semantics, _methodDefs[DefinedMethodKey(type, method)]);
    }

    private void AddGenericParameters(EntityHandle owner, IEnumerable<JsonElement> parameters)
    {
        foreach (JsonElement parameter in parameters.OrderBy(value => value.Int("index")))
        {
            GenericParameterAttributes attributes = GenericParameterAttributes.None;
            if (parameter.Bool("referenceType")) attributes |= GenericParameterAttributes.ReferenceTypeConstraint;
            if (parameter.Bool("valueType")) attributes |= GenericParameterAttributes.NotNullableValueTypeConstraint;
            if (parameter.Bool("defaultConstructor")) attributes |= GenericParameterAttributes.DefaultConstructorConstraint;
            GenericParameterHandle generic = _metadata.AddGenericParameter(owner, attributes, S(parameter.String("name")), parameter.Int("index"));
            foreach (JsonElement constraint in parameter.Array("constraints"))
                _metadata.AddGenericParameterConstraint(generic, TypeHandle(constraint));
        }
    }

    private BlobHandle DefinitionSignature(JsonElement method)
    {
        var blob = new BlobBuilder();
        MethodSignatureEncoder encoder = new BlobEncoder(blob).MethodSignature(
            SignatureCallingConvention.Default,
            method.Array("genericParameters").Count(),
            !method.Bool("static"));
        JsonElement[] parameters = method.Array("parameters").Select(parameter => parameter.Required("type")).ToArray();
        encoder.Parameters(parameters.Length,
            returnEncoder => EncodeReturn(returnEncoder, method.Required("returnType")),
            parameterEncoder => { foreach (JsonElement parameter in parameters) EncodeParameter(parameterEncoder.AddParameter(), parameter); });
        return _metadata.GetOrAddBlob(blob);
    }

    private BlobHandle MethodSignature(JsonElement signature)
    {
        var blob = new BlobBuilder();
        MethodSignatureEncoder encoder = new BlobEncoder(blob).MethodSignature(SignatureCallingConvention.Default, signature.Int("genericArity"), signature.Bool("hasThis"));
        JsonElement[] parameters = signature.Array("parameters").ToArray();
        encoder.Parameters(parameters.Length,
            returnEncoder => EncodeReturn(returnEncoder, signature.Required("returnType")),
            parameterEncoder => { foreach (JsonElement parameter in parameters) EncodeParameter(parameterEncoder.AddParameter(), parameter); });
        return _metadata.GetOrAddBlob(blob);
    }

    private BlobHandle PropertySignature(JsonElement property)
    {
        var blob = new BlobBuilder();
        new BlobEncoder(blob).PropertySignature(false).Parameters(0,
            returnEncoder => EncodeReturn(returnEncoder, property.Required("type")), _ => { });
        return _metadata.GetOrAddBlob(blob);
    }

    private void EncodeReturn(ReturnTypeEncoder encoder, JsonElement type)
    {
        if (type.String("kind") == "void") { encoder.Void(); return; }
        bool byRef = type.String("kind") == "byref";
        EncodeType(encoder.Type(byRef), byRef ? type.Required("element") : type);
    }

    private void EncodeParameter(ParameterTypeEncoder encoder, JsonElement type)
    {
        bool byRef = type.String("kind") == "byref";
        EncodeType(encoder.Type(byRef), byRef ? type.Required("element") : type);
    }

    private void EncodeLocal(LocalVariableTypeEncoder encoder, JsonElement type)
    {
        bool byRef = type.String("kind") == "byref";
        EncodeType(encoder.Type(byRef, false), byRef ? type.Required("element") : type);
    }

    private void EncodeType(SignatureTypeEncoder encoder, JsonElement type)
    {
        switch (type.String("kind"))
        {
            case "void": encoder.VoidPointer(); break;
            case "bool": encoder.Boolean(); break;
            case "char": encoder.Char(); break;
            case "int32": encoder.Int32(); break;
            case "int64": encoder.Int64(); break;
            case "native-int": encoder.IntPtr(); break;
            case "float32": encoder.Single(); break;
            case "float64": encoder.Double(); break;
            case "string": encoder.String(); break;
            case "object": encoder.Object(); break;
            case "array": EncodeType(encoder.SZArray(), type.Required("element")); break;
            case "named": encoder.Type(TypeHandle(type.Required("type")), false); break;
            case "generic-type": encoder.GenericTypeParameter(type.Int("index")); break;
            case "generic-method": encoder.GenericMethodTypeParameter(type.Int("index")); break;
            default: throw new InvalidDataException($"unsupported signature type: {type.GetRawText()}");
        }
    }

    private EntityHandle TypeToken(JsonElement type)
    {
        if (type.String("kind") == "named") return TypeHandle(type.Required("type"));
        string fullName = type.String("kind") switch
        {
            "bool" => "System.Boolean", "char" => "System.Char", "int32" => "System.Int32", "int64" => "System.Int64",
            "native-int" => "System.IntPtr", "float32" => "System.Single", "float64" => "System.Double",
            "string" => "System.String", "object" => "System.Object",
            _ => throw new InvalidDataException($"unsupported token type: {type.GetRawText()}")
        };
        return _typeRefs.Single(pair => pair.Key.Contains($"|{fullName}", StringComparison.Ordinal)).Value;
    }

    private EntityHandle TypeHandle(JsonElement typeRef)
    {
        string key = TypeKey(typeRef);
        if (_typeRefs.TryGetValue(key, out TypeReferenceHandle reference)) return reference;
        string defined = $"{typeRef.String("namespace")}.{typeRef.String("name")}";
        if (_typeDefs.TryGetValue(defined, out TypeDefinitionHandle definition)) return definition;
        throw new InvalidDataException($"unknown type reference: {key}");
    }

    private StringHandle S(string value) => _metadata.GetOrAddString(value);
    private static MethodAttributes Visibility(string value) => value switch
    {
        "private" => MethodAttributes.Private,
        "assembly" => MethodAttributes.Assembly,
        "public" => MethodAttributes.Public,
        _ => throw new InvalidDataException($"unknown method visibility: {value}")
    };
    private static IEnumerable<JsonElement> SortedMethods(JsonElement type) => type.Array("methods")
        .OrderBy(method => method.String("name"), StringComparer.Ordinal).ThenBy(MethodDefinitionSortKey, StringComparer.Ordinal);
    private static IEnumerable<JsonElement> SortedFields(JsonElement type) => type.Array("fields").OrderBy(field => field.String("name"), StringComparer.Ordinal);
    private static string AssemblyKey(JsonElement reference) => $"{reference.String("name")}|{reference.Required("version").GetRawText()}|{reference.OptionalString("publicKeyToken")}";
    private static string TypeKey(JsonElement type) => $"{AssemblyKey(type.Required("assembly"))}|{type.String("namespace")}.{type.String("name")}";
    private static string DefinedTypeKey(JsonElement type) => $"{type.String("namespace")}.{type.String("name")}";
    private static string DefinedMethodKey(JsonElement type, JsonElement method) => $"{DefinedTypeKey(type)}::{method.String("name")}|{method.Required("parameters").GetRawText()}";
    private static string MethodDefinitionSortKey(JsonElement method) => $"{method.Required("parameters").GetRawText()}|{method.Required("returnType").GetRawText()}";
    private static string MethodKey(JsonElement method) => $"{TypeKey(method.Required("declaringType"))}::{method.String("name")}|{method.Required("signature").GetRawText()}";
    private static bool IsTypeRef(JsonElement value) => value.ValueKind == JsonValueKind.Object && value.TryGetProperty("assembly", out _) && value.TryGetProperty("namespace", out _) && value.TryGetProperty("name", out _);
    private static BlobContentId DeterministicId(IEnumerable<Blob> blobs)
    {
        using var hash = IncrementalHash.CreateHash(HashAlgorithmName.SHA256);
        foreach (Blob blob in blobs) hash.AppendData(blob.GetBytes());
        return BlobContentId.FromHash(hash.GetHashAndReset());
    }
    private static void Walk(JsonElement value, Action<JsonElement> visit)
    {
        visit(value);
        if (value.ValueKind == JsonValueKind.Object)
            foreach (JsonProperty property in value.EnumerateObject()) Walk(property.Value, visit);
        else if (value.ValueKind == JsonValueKind.Array)
            foreach (JsonElement child in value.EnumerateArray()) Walk(child, visit);
    }
}

static class JsonExtensions
{
    public static JsonElement Required(this JsonElement value, string name) => value.TryGetProperty(name, out JsonElement property)
        ? property : throw new InvalidDataException($"missing JSON property '{name}'");
    public static JsonElement? Optional(this JsonElement value, string name) => value.TryGetProperty(name, out JsonElement property) && property.ValueKind != JsonValueKind.Null ? property : null;
    public static string String(this JsonElement value, string name) => value.Required(name).GetString() ?? throw new InvalidDataException($"JSON property '{name}' is null");
    public static string? OptionalString(this JsonElement value, string name) => value.Optional(name)?.GetString();
    public static int Int(this JsonElement value, string name) => value.Required(name).GetInt32();
    public static bool Bool(this JsonElement value, string name) => value.Required(name).GetBoolean();
    public static IEnumerable<JsonElement> Array(this JsonElement value, string name) => value.Required(name).EnumerateArray();
    public static Version Version(this JsonElement value, string name)
    {
        int[] parts = value.Required(name).EnumerateArray().Select(part => part.GetInt32()).ToArray();
        return new Version(parts[0], parts[1], parts[2], parts[3]);
    }
}
