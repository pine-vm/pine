using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.Syntax.Concrete;
using Pine.Core.Functional;
using System;
using System.Collections;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Collections.ObjectModel;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

using File = Pine.Core.Elm.Syntax.Concrete.File;
using Range = Pine.Core.Elm.Syntax.Concrete.Range;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

/// <summary>Canonicalized declarations and the references that demanded them.</summary>
/// <param name="Declarations">Required declarations with their caller-side syntax and diagnostics.</param>
/// <param name="DependencyChains">
/// First-demand paths from roots, reconstructed on access. Reading keys or counts does not expand paths.
/// </param>
public sealed record DeclarationCanonicalizationResult(
    IReadOnlyDictionary<DeclQualifiedName, CanonicalizationResult<Node<Declaration>>> Declarations,
    IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<DeclQualifiedName>> DependencyChains)
{
    /// <summary>Direct semantic dependencies, including signatures and constructor patterns.</summary>
    public IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<DeclQualifiedName>> Dependencies { get; init; } =
        ImmutableDictionary<DeclQualifiedName, IReadOnlyList<DeclQualifiedName>>.Empty;

    /// <summary>Resolved source references, including constructors whose owning declaration has another name.</summary>
    public IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<DeclarationReference>> References { get; init; } =
        ImmutableDictionary<DeclQualifiedName, IReadOnlyList<DeclarationReference>>.Empty;

    /// <summary>Signatures without executable bodies, including annotated effect and unavailable-kernel APIs.</summary>
    public ImmutableDictionary<string, TypeInference.InferredType> TypeOnlyFunctionSignatures { get; init; } = [];

    /// <summary>Shared dependency-closed artifacts. Source names and locations belong to this caller result only.</summary>
    public IReadOnlyDictionary<DeclQualifiedName, DeclarationUnits.UnitExport> UnitExports { get; init; } =
        ImmutableDictionary<DeclQualifiedName, DeclarationUnits.UnitExport>.Empty;

    /// <summary>Declaration-local reusable transformations, useful to consumers that do not need a CST.</summary>
    public IReadOnlyDictionary<DeclQualifiedName, DeclarationUnits.CanonicalDeclaration> Transformations { get; init; } =
        ImmutableDictionary<DeclQualifiedName, DeclarationUnits.CanonicalDeclaration>.Empty;

    /// <summary>Direct per-declaration reference-slot namespace arrays, avoiding source-range projection on discovery paths.</summary>
    internal IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<string[]>> SlotNamespaces { get; init; } =
        ImmutableDictionary<DeclQualifiedName, IReadOnlyList<string[]>>.Empty;

    /// <summary>Actual canonical body transformations performed by this invocation, excluding cache hits.</summary>
    public int TransformationCount { get; init; }
}

/// <summary>A source reference to a demanded declaration, retaining the referenced symbol and exact location.</summary>
public sealed record DeclarationReference(
    DeclQualifiedName Declaration,
    DeclQualifiedName ReferencedName,
    Range Range,
    bool IsTypeReference)
{
    /// <summary>The reference resolves to type information, not an executable declaration.</summary>
    public bool IsTypeOnly { get; init; }
}

public partial class Canonicalization
{
    internal sealed class DeclarationDependencyChains(
        Dictionary<DeclQualifiedName, DeclQualifiedName?> predecessors)
        : IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<DeclQualifiedName>>
    {
        internal IReadOnlyDictionary<DeclQualifiedName, DeclQualifiedName?> Predecessors { get; } =
            new ReadOnlyDictionary<DeclQualifiedName, DeclQualifiedName?>(predecessors);

        public int Count => Predecessors.Count;

        public IEnumerable<DeclQualifiedName> Keys => Predecessors.Keys;

        public IEnumerable<IReadOnlyList<DeclQualifiedName>> Values => Keys.Select(Reconstruct);

        public IReadOnlyList<DeclQualifiedName> this[DeclQualifiedName key] => Reconstruct(key);

        public bool ContainsKey(DeclQualifiedName key) => Predecessors.ContainsKey(key);

        public bool TryGetValue(
            DeclQualifiedName key,
            [MaybeNullWhen(false)] out IReadOnlyList<DeclQualifiedName> value)
        {
            if (!ContainsKey(key))
            {
                value = null;
                return false;
            }

            value = Reconstruct(key);
            return true;
        }

        public IEnumerator<KeyValuePair<DeclQualifiedName, IReadOnlyList<DeclQualifiedName>>> GetEnumerator()
        {
            foreach (var key in Keys)
                yield return KeyValuePair.Create(key, Reconstruct(key));
        }

        IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();

        private IReadOnlyList<DeclQualifiedName> Reconstruct(DeclQualifiedName key)
        {
            var chain = new Stack<DeclQualifiedName>();

            for (var current = key; current is not null; current = Predecessors[current])
                chain.Push(current);

            return [.. chain];
        }
    }

    /// <summary>
    /// Resolves complete top-level declarations on demand. Reading a scope does not demand its bodies.
    /// </summary>
    public static Result<string, DeclarationCanonicalizationResult> CanonicalizeDeclarations(
        IReadOnlyList<File> sources,
        IReadOnlyCollection<DeclQualifiedName> roots,
        ImplicitImportConfig? implicitImports = null,
        DeclarationCache? cache = null,
        IReadOnlyDictionary<string, ElmModuleTypeInterface>? moduleTypeInterfaces = null,
        bool useSourceModuleTypeInterfaces = true) =>
        CanonicalizeDeclarations(
            sources,
            roots,
            implicitImports,
            cache,
            canonicalizedDependencies: null,
            moduleTypeInterfaces,
            useSourceModuleTypeInterfaces);

    internal static Result<string, DeclarationCanonicalizationResult> CanonicalizeDeclarations(
        IReadOnlyList<File> sources,
        IReadOnlyCollection<DeclQualifiedName> roots,
        ImplicitImportConfig? implicitImports,
        DeclarationCache? cache,
        IReadOnlySet<DeclQualifiedName>? canonicalizedDependencies,
        IReadOnlyDictionary<string, ElmModuleTypeInterface>? moduleTypeInterfaces = null,
        bool useSourceModuleTypeInterfaces = true,
        bool preserveOperatorApplications = false,
        bool allowUnboundQualifiedReferences = false,
        bool includeConcretePresentation = true,
        bool includeSourceReferences = true)
    {
        if (roots.Count is 0)
        {
            return
                new DeclarationCanonicalizationResult(
                    ImmutableDictionary<DeclQualifiedName, CanonicalizationResult<Node<Declaration>>>.Empty,
                    ImmutableDictionary<DeclQualifiedName, IReadOnlyList<DeclQualifiedName>>.Empty);
        }

        implicitImports ??= ImplicitImportConfig.Default;
        moduleTypeInterfaces ??= ElmModuleTypeInterface.Standard;
        var files = sources.ToList();
        var sourceExports = BuildModuleExportsMap(files);
        var exports = AddTypeInterfaceExports(sourceExports, moduleTypeInterfaces);
        var infixes = BuildModuleInfixMap(files);

        var duplicateScopes =
            files
            .GroupBy(file => string.Join(".", Module.GetModuleName(file.ModuleDefinition.Value).Value))
            .Where(group => group.Count() > 1)
            .Select(group => group.Key)
            .ToHashSet(StringComparer.Ordinal);

        var contexts = new Dictionary<File, CanonicalizationContext>();

        var declarations = new Dictionary<DeclQualifiedName, List<(File file, Node<Declaration> declaration)>>();

        var symbols =
            new Dictionary<(DeclQualifiedName Name, bool Type),
            List<(File file, Node<Declaration> declaration)>>();

        foreach (var file in files)
        {
            var moduleName = Module.GetModuleName(file.ModuleDefinition.Value).Value;

            foreach (var declaration in file.Declarations)
            {
                var name = DeclQualifiedName.Create(moduleName, GetDeclarationName(declaration.Value));

                if (!declarations.TryGetValue(name, out var declarationsWithName))
                    declarations.Add(name, declarationsWithName = []);

                declarationsWithName.Add((file, declaration));

                switch (declaration.Value)
                {
                    case Declaration.FunctionDeclaration:
                    case Declaration.PortDeclaration:
                    case Declaration.InfixDeclaration:
                        AddQualified(name, false, declaration);
                        break;

                    case Declaration.AliasDeclaration alias:
                        AddQualified(name, true, declaration);

                        if (alias.TypeAlias.TypeAnnotation.Value is TypeAnnotation.Record)
                            AddQualified(name, false, declaration);

                        break;

                    case Declaration.ChoiceTypeDeclaration choice:
                        AddQualified(name, true, declaration);

                        foreach (var constructor in choice.TypeDeclaration.Constructors)
                            Add(constructor.Value.Name.Value, false, declaration);

                        break;

                    default:
                        throw new NotImplementedException(
                            $"{nameof(CanonicalizeDeclarations)} does not handle declaration variant: {declaration.Value.GetType().Name}");
                }
            }

            void Add(string name, bool type, Node<Declaration> declaration) =>
                AddQualified(DeclQualifiedName.Create(moduleName, name), type, declaration);

            void AddQualified(DeclQualifiedName qualifiedName, bool type, Node<Declaration> declaration)
            {
                if (!symbols.TryGetValue((qualifiedName, type), out var candidates))
                    symbols.Add((qualifiedName, type), candidates = []);

                candidates.Add((file, declaration));
            }
        }

        var native = new SymbolResolution.Native();
        var typeOnly = new SymbolResolution.TypeOnly(new([]));
        var ambiguous = new SymbolResolution.Ambiguous();

        var missing =
            Enum.GetValues<SymbolAvailability>().ToDictionary(
                availability => availability,
                availability => new SymbolResolution.Missing(availability));

        var resolvedSymbols =
            symbols.ToDictionary(
                entry => entry.Key,
                entry =>
                {
                    if (entry.Value.Count is not 1 ||
                        duplicateScopes.Contains(string.Join(".", entry.Key.Name.Namespaces)))
                    {
                        return (SymbolResolution)ambiguous;
                    }

                    var ownerDeclName = GetDeclarationName(entry.Value[0].declaration.Value);

                    var ownerName =
                        string.Equals(ownerDeclName, entry.Key.Name.DeclName, StringComparison.Ordinal)
                        ?
                        entry.Key.Name
                        :
                        DeclQualifiedName.Create(entry.Key.Name.Namespaces, ownerDeclName);

                    return new SymbolResolution.Declaration(ownerName);
                });

        var moduleNames = files.Select(file => Module.GetModuleName(file.ModuleDefinition.Value).Value).ToArray();

        var sourceSignatures = new Dictionary<DeclQualifiedName, TypeOnlySignature>();
        var effectOperations = new Dictionary<DeclQualifiedName, TypeOnlySignature>();

        foreach (var file in files)
        {
            if (file.ModuleDefinition.Value is not Module.EffectModule effect)
                continue;

            var moduleName = Module.GetModuleName(file.ModuleDefinition.Value).Value;

            if (duplicateScopes.Contains(string.Join(".", moduleName)))
                continue;

            AddOperation("command", effect.ModuleData.Command, ["Platform", "Cmd"], "Cmd");
            AddOperation("subscription", effect.ModuleData.Subscription, ["Platform", "Sub"], "Sub");

            void AddOperation(string name, Node<string>? payloadType, string[] resultModule, string resultType)
            {
                if (payloadType is null)
                    return;

                var message = new TypeInference.InferredType.TypeVariable("msg");
                var payload = DeclQualifiedName.Create(moduleName, payloadType.Value);

                effectOperations.Add(
                    DeclQualifiedName.Create(moduleName, name),
                    new(
                        new TypeInference.InferredType.FunctionType(
                            new TypeInference.InferredType.ChoiceType(moduleName, payloadType.Value, [message]),
                            new TypeInference.InferredType.ChoiceType(resultModule, resultType, [message])),
                        declarations.ContainsKey(payload) ? [payload] : []));
            }
        }

        var defaultOverlay = new DefaultImportOverlay(implicitImports, exports);

        CanonicalizationContext GetContext(File file)
        {
            if (!contexts.TryGetValue(file, out var context))
            {
                context =
                    BuildContext(file, exports, infixes, implicitImports, defaultOverlay) with
                    {
                        PreserveOperatorApplications = preserveOperatorApplications,
                        LookupSymbol = LookupSymbol,
                        LookupAvailability = LookupAvailability
                    };

                contexts[file] = context;
            }

            return context;
        }

        foreach (var file in files.Where(
            file =>
            useSourceModuleTypeInterfaces &&
            (file.ModuleDefinition.Value is Module.EffectModule ||
            HasUnavailableKernelReferences(file))))
        {
            var moduleName = Module.GetModuleName(file.ModuleDefinition.Value).Value;

            if (duplicateScopes.Contains(string.Join(".", moduleName)))
                continue;

            var publicValues = sourceExports[string.Join(".", moduleName)].ValueExports;

            foreach (var declaration in file.Declarations)
            {
                if (declaration.Value is
                    not Declaration.FunctionDeclaration
                    { Function.Signature: { } signature } function ||
                    !publicValues.Contains(function.Function.Declaration.Value.Name.Value))
                {
                    continue;
                }

                var dependencies = new HashSet<DeclQualifiedName>();
                var context = GetContext(file) with { ResolveReference = ResolveSignatureReference };
                var annotation = CanonicalizeTypeAnnotationNode(signature.Value.TypeAnnotation, context);

                if (annotation.Errors.Count is 0)
                {
                    sourceSignatures.Add(
                        DeclQualifiedName.Create(moduleName, function.Function.Declaration.Value.Name.Value),
                        new(
                            TypeInference.TypeAnnotationToInferredType(
                                Syntax.Abstract.ConvertFromConcrete.FromTypeAnnotation(annotation.Value.Value)),
                            [.. dependencies.Order()]));
                }

                IReadOnlyList<CanonicalizationError> ResolveSignatureReference(
                    IReadOnlyList<string> module, string symbol, bool typeReference, Range range)
                {
                    var reference = DeclQualifiedName.Create(module, symbol);

                    var resolution = LookupSymbol(reference, typeReference);

                    switch (resolution)
                    {
                        case SymbolResolution.Native:
                        case SymbolResolution.TypeOnly:
                            return [];

                        case SymbolResolution.Declaration resolved:
                            dependencies.Add(resolved.Owner);
                            return [];

                        case SymbolResolution.Ambiguous:
                            return [new CanonicalizationError.NamingClash(range, reference.FullName)];

                        case SymbolResolution.Missing:
                            return [new CanonicalizationError.UnresolvedReference(range, reference.FullName)];

                        default:
                            throw new NotImplementedException(
                                $"{nameof(ResolveSignatureReference)} does not handle symbol resolution: {resolution.GetType().Name}");
                    }
                }
            }
        }

        bool HasUnavailableKernelReferences(File file)
        {
            bool Unavailable(IReadOnlyList<string> name)
            {
                if (name.Count < 2)
                    return false;

                var isKernel =
                    (name[0] is "Elm" && name[1] is "Kernel") ||
                    (name.Count >= 4 && name[0] is "PineUnavailable" && name[2] is "Elm" && name[3] is "Kernel");

                if (!isKernel)
                    return false;

                return !sourceExports.ContainsKey(string.Join(".", name));
            }

            for (var index = 0; index < file.Imports.Count; index++)
            {
                if (Unavailable(file.Imports[index].Value.ModuleName.Value))
                    return true;
            }

            for (var index = 0; index < file.Declarations.Count; index++)
            {
                if (file.Declarations[index].Value is Declaration.FunctionDeclaration function &&
                    UsesKernel(function.Function.Declaration.Value.Expression))
                {
                    return true;
                }
            }

            return false;

            bool UsesKernel(Node<Expression> node)
            {
                switch (node.Value)
                {
                    case Expression.Identifier identifier:
                        return Unavailable(identifier.ModuleName);

                    case Expression.Application application:
                        if (UsesKernel(application.Function))
                            return true;

                        for (var index = 0; index < application.Arguments.Count; index++)
                        {
                            if (UsesKernel(application.Arguments[index]))
                                return true;
                        }

                        return false;

                    case Expression.OperatorApplication application:
                        return UsesKernel(application.Left) || UsesKernel(application.Right);

                    case Expression.IfBlock conditional:
                        return
                            UsesKernel(conditional.Condition) ||
                            UsesKernel(conditional.ThenBlock) ||
                            UsesKernel(conditional.ElseBlock);

                    case Expression.CaseExpression cases:
                        if (UsesKernel(cases.CaseBlock.Expression))
                            return true;

                        for (var index = 0; index < cases.CaseBlock.Cases.Count; index++)
                        {
                            if (UsesKernel(cases.CaseBlock.Cases[index].Expression))
                                return true;
                        }

                        return false;

                    case Expression.LetExpression let:
                        if (UsesKernel(let.Value.Expression))
                            return true;

                        for (var index = 0; index < let.Value.Declarations.Count; index++)
                        {
                            switch (let.Value.Declarations[index].Value)
                            {
                                case Expression.LetDeclaration.LetFunction function:
                                    if (UsesKernel(function.Function.Declaration.Value.Expression))
                                        return true;

                                    break;

                                case Expression.LetDeclaration.LetDestructuring destructuring:
                                    if (UsesKernel(destructuring.Expression))
                                        return true;

                                    break;

                                default:
                                    throw new NotImplementedException(
                                        $"{nameof(HasUnavailableKernelReferences)} does not handle let declaration variant: {let.Value.Declarations[index].Value.GetType().Name}");
                            }
                        }

                        return false;

                    case Expression.LambdaExpression lambda:
                        return UsesKernel(lambda.Lambda.Expression);

                    case Expression.Parenthesized parenthesized:
                        return UsesKernel(parenthesized.Expression);

                    case Expression.Negation negation:
                        return UsesKernel(negation.Expression);

                    case Expression.ListExpr list:
                        for (var index = 0; index < list.Elements.Count; index++)
                        {
                            if (UsesKernel(list.Elements[index]))
                                return true;
                        }

                        return false;

                    case Expression.TupledExpression tuple:
                        for (var index = 0; index < tuple.Elements.Count; index++)
                        {
                            if (UsesKernel(tuple.Elements[index]))
                                return true;
                        }

                        return false;

                    case Expression.RecordExpr record:
                        for (var index = 0; index < record.Fields.Count; index++)
                        {
                            if (UsesKernel(record.Fields[index].ValueExpr))
                                return true;
                        }

                        return false;

                    case Expression.RecordAccess access:
                        return UsesKernel(access.Record);

                    case Expression.RecordUpdateExpression update:
                        for (var index = 0; index < update.Fields.Count; index++)
                        {
                            if (UsesKernel(update.Fields[index].ValueExpr))
                                return true;
                        }

                        return false;

                    case Expression.UnitExpr:
                    case Expression.StringLiteral:
                    case Expression.MultilineStringLiteral:
                    case Expression.CharLiteral:
                    case Expression.IntegerLiteral:
                    case Expression.FloatLiteral:
                    case Expression.PrefixOperator:
                    case Expression.RecordAccessFunction:
                    case Expression.GLSLExpression:
                        return false;

                    default:
                        throw new NotImplementedException(
                            $"{nameof(HasUnavailableKernelReferences)} does not handle expression variant: {node.Value.GetType().Name}");
                }
            }
        }

        var pending = new Queue<DeclQualifiedName>();
        var predecessors = new Dictionary<DeclQualifiedName, DeclQualifiedName?>();
        var results = new Dictionary<DeclQualifiedName, CanonicalizationResult<Node<Declaration>>>();
        var references = new Dictionary<DeclQualifiedName, IReadOnlyList<DeclQualifiedName>>();
        var slotNamespaces = new Dictionary<DeclQualifiedName, IReadOnlyList<string[]>>();

        var sourceReferences =
            includeSourceReferences ? new Dictionary<DeclQualifiedName, IReadOnlyList<DeclarationReference>>() : null;

        var unitPreparations = new Dictionary<DeclQualifiedName, UnitPreparation>();
        var semanticStorage = cache?.Semantic ?? new DeclarationUnits.DeclarationUnitCache();
        var transformationCount = 0;
        var hasErrors = false;

        foreach (var root in roots.Distinct().Order())
        {
            if (!declarations.TryGetValue(root, out var candidates))
                return $"Root declaration '{root.FullName}' was not found.";

            if (candidates.Count is not 1)
                return $"Root declaration '{root.FullName}' is ambiguous between multiple declarations.";

            if (duplicateScopes.Contains(string.Join(".", root.Namespaces)))
                return $"Root declaration '{root.FullName}' belongs to a duplicate module namespace.";

            Demand(root, predecessor: null);
        }

        while (pending.TryDequeue(out var name))
        {
            var (file, declaration) = declarations[name][0];
            var context = GetContext(file);

            var preparation =
                PrepareUnitDeclaration(
                    declaration,
                    context,
                    semanticStorage,
                    InterfaceShape,
                    frozen: canonicalizedDependencies?.Contains(name) is true,
                    allowUnboundQualifiedReferences: allowUnboundQualifiedReferences,
                    includeConcretePresentation: includeConcretePresentation);

            unitPreparations.Add(name, preparation);

            if (preparation.Transformed)
                transformationCount++;

            if (preparation.Presentation.Errors.Count > 0)
                hasErrors = true;

            results[name] = preparation.Presentation;
            references[name] = [.. preparation.Slots.SelectMany(slot => slot.Dependencies).Distinct().Order()];

            if (preparation.Slots.Count is 0)
            {
                slotNamespaces[name] = [];
            }
            else
            {
                var namespaces = new string[preparation.Slots.Count][];

                for (var index = 0; index < preparation.Slots.Count; index++)
                {
                    var ns = preparation.Slots[index].Reference.Namespaces;
                    namespaces[index] = ns is string[] array ? array : [.. ns];
                }

                slotNamespaces[name] = namespaces;
            }

            sourceReferences?[name] = BuildDeclarationReferences(declaration, preparation);

            foreach (var dependency in references[name])
                Demand(dependency, name);

        }

        if (sourceReferences is null && hasErrors)
        {
            sourceReferences =
                new Dictionary<DeclQualifiedName, IReadOnlyList<DeclarationReference>>(unitPreparations.Count);

            foreach (var (name, preparation) in unitPreparations)
                sourceReferences[name] = BuildDeclarationReferences(declarations[name][0].declaration, preparation);
        }

        return
            new DeclarationCanonicalizationResult(results, new DeclarationDependencyChains(predecessors))
            {
                Dependencies = references,
                References =
                (IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<DeclarationReference>>?)sourceReferences ??
                ImmutableDictionary<DeclQualifiedName, IReadOnlyList<DeclarationReference>>.Empty,
                Transformations = unitPreparations.ToDictionary(entry => entry.Key, entry => entry.Value.Canonical),
                SlotNamespaces = slotNamespaces,
                TransformationCount = transformationCount,
                UnitExports = CreateDemandUnitExports(unitPreparations, references, semanticStorage),
                TypeOnlyFunctionSignatures =
                ElmModuleTypeInterface.FunctionSignatures(moduleTypeInterfaces).SetItems(
                    sourceSignatures.Concat(effectOperations).Select(
                        entry => KeyValuePair.Create(entry.Key.FullName, entry.Value.Type)))
            };

        static IReadOnlyList<DeclarationReference> BuildDeclarationReferences(
            Node<Declaration> declaration,
            UnitPreparation preparation)
        {
            var refs = preparation.Canonical.References;

            if (refs.Count is 0)
                return [];

            var array = new DeclarationReference[refs.Count];

            for (var index = 0; index < refs.Count; index++)
            {
                var reference = refs[index];
                var slot = preparation.Slots[reference.Slot];

                array[index] =
                    new DeclarationReference(
                        slot.Owner ?? slot.Reference,
                        DeclQualifiedName.Create(slot.Reference.Namespaces, reference.Symbol),
                        SourceLookup.NameRangeAtNodePath(declaration, reference.Path) ??
                        throw new InvalidOperationException("Resolved reference has no corresponding source path."),
                        reference.IsType)
                    {
                        IsTypeOnly = reference.IsTypeOnly
                    };
            }

            return array;
        }

        void Demand(DeclQualifiedName name, DeclQualifiedName? predecessor)
        {
            if (predecessors.TryAdd(name, predecessor))
                pending.Enqueue(name);
        }

        DeclarationUnits.InterfaceDefinition InterfaceShape(DeclQualifiedName name, bool type)
        {
            if (!type &&
                (sourceSignatures.TryGetValue(name, out var signature) ||
                effectOperations.TryGetValue(name, out signature)))
            {
                return DeclarationUnits.InterfaceShapes.Value(name.DeclName, signature.Type);
            }

            var module = moduleTypeInterfaces[string.Join(".", name.Namespaces)];

            return
                type
                ?
                DeclarationUnits.InterfaceShapes.OpaqueType(name.DeclName, module.Types[name.DeclName])
                :
                DeclarationUnits.InterfaceShapes.Value(name.DeclName, module.Values[name.DeclName]);
        }

        SymbolAvailability LookupAvailability(DeclQualifiedName reference, bool typeReference)
        {
            if (symbols.ContainsKey((reference, typeReference)))
                return SymbolAvailability.Declared;

            if (symbols.ContainsKey((reference, !typeReference)))
                return SymbolAvailability.OtherNamespace;

            if (moduleTypeInterfaces.TryGetValue(string.Join(".", reference.Namespaces), out var moduleInterface))
            {
                if (typeReference
                ?
                moduleInterface.Values.ContainsKey(reference.DeclName)
                :
                moduleInterface.Types.ContainsKey(reference.DeclName))
                {
                    return SymbolAvailability.OtherNamespace;
                }

                return SymbolAvailability.MissingName;
            }

            if (reference.Namespaces.Count is 1 &&
                reference.Namespaces[0] is "Basics" or "Debug" or "Pine_kernel" or "Pine_builtin")
            {
                return SymbolAvailability.MissingName;
            }

            foreach (var moduleName in moduleNames)
            {
                if (ModuleNameComparer.Equal(moduleName, reference.Namespaces))
                    return SymbolAvailability.MissingName;
            }

            return SymbolAvailability.MissingModule;
        }

        SymbolResolution LookupSymbol(DeclQualifiedName reference, bool typeReference)
        {
            if (!IsNativeReference(reference))
            {
                var moduleName = string.Join(".", reference.Namespaces);

                if (!typeReference && !duplicateScopes.Contains(moduleName) &&
                    (sourceSignatures.TryGetValue(reference, out var signature) ||
                    effectOperations.TryGetValue(reference, out signature)))
                {
                    return new SymbolResolution.TypeOnly(new(signature.Dependencies));
                }

                if (!duplicateScopes.Contains(moduleName) &&
                    moduleTypeInterfaces.TryGetValue(moduleName, out var moduleInterface) &&
                    (typeReference
                    ?
                    moduleInterface.Types.ContainsKey(reference.DeclName)
                    :
                    moduleInterface.Values.ContainsKey(reference.DeclName)) &&
                    (!resolvedSymbols.ContainsKey((reference, typeReference)) ||
                    !sourceExports.TryGetValue(moduleName, out var implementedExports) ||
                    !(typeReference ? implementedExports.TypeExports : implementedExports.ValueExports).Contains(
                        reference.DeclName)))
                {
                    return typeOnly;
                }

                return
                    resolvedSymbols.TryGetValue((reference, typeReference), out var resolved)
                    ?
                    resolved
                    :
                    missing[LookupAvailability(reference, typeReference)];
            }

            var available =
                IsIntrinsicReference(reference, typeReference) ||
                reference.Namespaces[0] is "Basics" &&
                (symbols.ContainsKey((reference, typeReference)) ||
                !typeReference &&
                implicitImports.ValueImports.TryGetValue(reference.DeclName, out var implicitModule) &&
                implicitModule.Length is 1 && implicitModule[0] is "Basics");

            return available ? native : missing[LookupAvailability(reference, typeReference)];
        }

        bool IsIntrinsicReference(DeclQualifiedName reference, bool typeReference)
        {
            if (!IsNativeReference(reference))
                return false;

            return reference.Namespaces[0] switch
            {
                "Basics" =>
                typeReference
                ?
                reference.DeclName is "Int" or "Float" or "Bool" or "Never" or "Order"
                :
                CoreLibraryModule.CoreBasics.GetBasicsFunctionInfo(reference.DeclName) is not null ||
                CoreLibraryModule.CoreBasics.GetFunctionValue(reference.DeclName) is not null ||
                reference.DeclName is "True" or "False" or "LT" or "EQ" or "GT",

                "Debug" => !typeReference && reference.DeclName is "log" or "todo" or "toString",
                "List" => typeReference && reference.DeclName is "List",
                "Pine_kernel" or "Pine_builtin" => true,

                _ =>
                throw new NotImplementedException($"Unexpected native namespace: {reference.Namespaces[0]}")
            };
        }
    }

    private sealed record TypeOnlySignature(
        TypeInference.InferredType Type,
        IReadOnlyList<DeclQualifiedName> Dependencies);

    internal static string GetDeclarationName(Declaration declaration) =>
        declaration switch
        {
            Declaration.FunctionDeclaration function => function.Function.Declaration.Value.Name.Value,
            Declaration.AliasDeclaration alias => alias.TypeAlias.Name.Value,
            Declaration.ChoiceTypeDeclaration choice => choice.TypeDeclaration.Name.Value,
            Declaration.InfixDeclaration infix => infix.Infix.Operator.Value,
            Declaration.PortDeclaration port => port.Signature.Name.Value,

            _ =>
            throw new NotImplementedException(
                $"{nameof(GetDeclarationName)} does not handle declaration variant: {declaration.GetType().Name}")
        };

    internal static ImmutableDictionary<string, ModuleExports> BuildImportExportsMap(
        IReadOnlyList<File> sources,
        IReadOnlyDictionary<string, ElmModuleTypeInterface> moduleTypeInterfaces) =>
        AddTypeInterfaceExports(BuildModuleExportsMap(sources), moduleTypeInterfaces);

    /// <summary>Checks the module's exposing clause, and its imports if they were not already validated.</summary>
    internal static IReadOnlyList<CanonicalizationError> ValidateImportsAndExposing(
        File file,
        IReadOnlyDictionary<string, ModuleExports>? importExports)
    {
        var errors = new List<CanonicalizationError>();

        if (importExports is not null)
        {
            foreach (var import in file.Imports)
            {
                var moduleName = string.Join(".", import.Value.ModuleName.Value);

                if (!importExports.TryGetValue(moduleName, out var available))
                {
                    if (moduleName is not ("Basics" or "Debug" or "Pine_kernel" or "Pine_builtin"))
                    {
                        errors.Add(
                            new CanonicalizationError.UnresolvedReference(import.Value.ModuleName.Range, moduleName));
                    }

                    continue;
                }

                if (import.Value.ExposingList?.ExposingList.Value is Exposing.Explicit exposed)
                    CheckExposing(exposed, available, moduleName);
            }
        }

        var exposing =
            file.ModuleDefinition.Value switch
            {
                Module.NormalModule normal => normal.ModuleData.ExposingList.Value,
                Module.PortModule port => port.ModuleData.ExposingList.Value,
                Module.EffectModule effect => effect.ModuleData.ExposingList.Value,

                _ =>
                throw new NotImplementedException(
                    $"{nameof(ValidateImportsAndExposing)} does not handle module variant: {file.ModuleDefinition.Value.GetType().Name}")
            };

        if (exposing is not Exposing.Explicit ownExports)
            return errors;

        var currentModule = string.Join(".", Module.GetModuleName(file.ModuleDefinition.Value).Value);

        var localExports =
            BuildModuleExportsMap(
                [
                file with
                {
                    ModuleDefinition =
                    file.ModuleDefinition with
                    {
                        Value =
                        file.ModuleDefinition.Value switch
                        {
                            Module.NormalModule normal =>
                            normal with
                            {
                                ModuleData =
                                normal.ModuleData with
                                {
                                    ExposingList =
                                    normal.ModuleData.ExposingList with
                                    {
                                        Value =
                                        new Exposing.All(normal.ModuleData.ExposingList.Range)
                                    }
                                }
                            },

                            Module.PortModule port =>
                            port with
                            {
                                ModuleData =
                                port.ModuleData with
                                {
                                    ExposingList =
                                    port.ModuleData.ExposingList with
                                    {
                                        Value =
                                        new Exposing.All(port.ModuleData.ExposingList.Range)
                                    }
                                }
                            },

                            Module.EffectModule effect =>
                            effect with
                            {
                                ModuleData =
                                effect.ModuleData with
                                {
                                    ExposingList =
                                    effect.ModuleData.ExposingList with
                                    {
                                        Value =
                                        new Exposing.All(effect.ModuleData.ExposingList.Range)
                                    }
                                }
                            },

                            _ =>
                            throw new NotImplementedException(
                                $"{nameof(ValidateImportsAndExposing)} does not handle module variant: {file.ModuleDefinition.Value.GetType().Name}")
                        }
                    }
                }
                ]);

        CheckExposing(ownExports, localExports[currentModule], currentModule);

        return errors;

        void CheckExposing(Exposing.Explicit exposed, ModuleExports available, string moduleName)
        {
            foreach (var node in exposed.Nodes)
            {
                var valid =
                    node.Value switch
                    {
                        TopLevelExpose.FunctionExpose function => available.ValueExports.Contains(function.Name),
                        TopLevelExpose.InfixExpose infix => available.ValueExports.Contains(infix.Name),
                        TopLevelExpose.TypeOrAliasExpose type => available.TypeExports.Contains(type.Name),

                        TopLevelExpose.TypeExpose type =>
                        available.TypeExports.Contains(type.ExposedType.Name) &&
                        (type.ExposedType.Open is null ||
                        available.TypeConstructors.ContainsKey(type.ExposedType.Name)),

                        _ =>
                        throw new NotImplementedException(
                            $"{nameof(CheckExposing)} does not handle exposing variant: {node.Value.GetType().Name}")
                    };

                if (!valid)
                {
                    var name =
                        node.Value switch
                        {
                            TopLevelExpose.FunctionExpose function => function.Name,
                            TopLevelExpose.InfixExpose infix => infix.Name,
                            TopLevelExpose.TypeOrAliasExpose type => type.Name,
                            TopLevelExpose.TypeExpose type => type.ExposedType.Name,

                            _ =>
                            throw new NotImplementedException(
                                $"{nameof(CheckExposing)} does not handle exposing variant: {node.Value.GetType().Name}")
                        };

                    errors.Add(new CanonicalizationError.UnresolvedReference(node.Range, moduleName + "." + name));
                }
            }
        }
    }

    private static ImmutableDictionary<string, ModuleExports> AddTypeInterfaceExports(
        ImmutableDictionary<string, ModuleExports> exports,
        IReadOnlyDictionary<string, ElmModuleTypeInterface> interfaces)
    {
        foreach (var (name, moduleInterface) in interfaces)
        {
            var existing =
                exports.GetValueOrDefault(name) ??
                new ModuleExports([], [], []);

            exports =
                exports.SetItem(
                    name,
                    existing with
                    {
                        TypeExports = existing.TypeExports.Union(moduleInterface.Types.Keys),
                        ValueExports = existing.ValueExports.Union(moduleInterface.Values.Keys),
                        TypeConstructors = moduleInterface.TypeConstructors.SetItems(existing.TypeConstructors)
                    });
        }

        return exports;
    }

    private static bool IsNativeReference(DeclQualifiedName name) =>
        name.Namespaces.Count is 1 && name.Namespaces[0] is "Basics" or "Debug" or "Pine_kernel" or "Pine_builtin" ||
        name.FullName is "List.List";
}
