using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits;
using Pine.Core.Elm.Syntax.Concrete;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Abstract = Pine.Core.Elm.Syntax.Abstract;
using Range = Pine.Core.Elm.Syntax.Concrete.Range;
using UnitCanonicalization = Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits.Canonicalize;

using static Pine.Core.Elm.Syntax.ElmSyntaxPath;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

public partial class Canonicalization
{
    private static readonly IComparer<ReadOnlyMemory<byte>> s_syntaxHashOrder =
        Comparer<ReadOnlyMemory<byte>>.Create(static (left, right) => left.Span.SequenceCompareTo(right.Span));

    private sealed record SourceSlot(DeclQualifiedName Reference, DeclQualifiedName? Owner,
        IReadOnlyList<DeclQualifiedName> Dependencies, InterfaceDefinition? Interface = null);

    private sealed record UnitPreparation(
        CanonicalDeclaration Canonical,
        IReadOnlyList<SourceSlot> Slots,
        CanonicalizationResult<Node<Declaration>> Presentation,
        bool Transformed,
        string Intrinsic,
        bool Closed);

    private static readonly string[] s_selfNamespace = ["Self"];

    private static readonly string[][] s_dependencyNamespaces = CreateDependencyNamespaces(256);

    private static string[][] CreateDependencyNamespaces(int count)
    {
        var table = new string[count][];

        for (var i = 0; i < count; i++)
            table[i] = ["Dependency", "D" + i];

        return table;
    }

    private static UnitPreparation PrepareUnitDeclaration(
        Node<Declaration> declaration,
        CanonicalizationContext context,
        DeclarationUnitCache storage,
        Func<DeclQualifiedName, bool, InterfaceDefinition> interfaceShape,
        bool frozen = false,
        bool allowUnboundQualifiedReferences = false,
        bool includeConcretePresentation = true)
    {
        var ownerQualifierIsImportAlias =
            !frozen &&
            context.AliasMap.TryGetValue("module:" + string.Join(".", context.CurrentModuleName), out var aliasedModule) &&
            !ModuleNameComparer.Equal(aliasedModule, context.CurrentModuleName);

        var converted = Abstract.ConvertFromConcrete.FromDeclaration(declaration.Value);

        var syntax =
            ownerQualifierIsImportAlias
            ?
            converted
            :
            UnitCanonicalization.MapNames(
                converted,
                (name, _) =>
                ModuleNameComparer.Equal(name.Namespaces, context.CurrentModuleName)
                ?
                DeclQualifiedName.CreateOwned(s_selfNamespace, name.DeclName)
                :
                name,
                mayRewriteNamespace: ns => ModuleNameComparer.Equal(ns, context.CurrentModuleName),
                mayRewriteOperator: static op => op.Contains('.'));

        if (!storage.Queries.TryGetValue(syntax, out var questions))
        {
            questions = UnitCanonicalization.Questions(syntax);
            storage.Queries.Set(syntax, questions);
        }

        var slots = new List<SourceSlot>();
        var slotIndices = new Dictionary<DeclQualifiedName, int>();
        var answers = new List<ResolutionAnswer>();
        var targets = new Dictionary<NameQuery, DeclQualifiedName>();

        var queryNames =
            questions.Where(query => query.Kind is not QueryKind.FreshBinding)
            .Select(query => query.Name).ToHashSet(StringComparer.Ordinal);

        foreach (var query in questions)
        {
            if (query.Kind is QueryKind.FreshBinding)
            {
                var candidate = query.Name;

                for (var index = 1; ; index++)
                {
                    var present =
                        queryNames.Contains(candidate) || context.ContainsModuleDeclaration(candidate) ||
                        context.GetImport(false, candidate) is not null;

                    answers.Add(
                        new(
                            new(QueryKind.FreshBinding, "", candidate),
                            present ? ResolutionKind.Present : ResolutionKind.Absent));

                    if (!present)
                        break;

                    candidate = query.Name + index;
                }

                continue;
            }

            answers.Add(Resolve(query));
        }

        var input = new CanonicalizationInput(syntax, new(answers), context.PreserveOperatorApplications);
        var transformed = !storage.Canonical.TryGetValue(input, out var canonical);

        if (transformed)
        {
            canonical = UnitCanonicalization.Apply(input);
            storage.Canonical.Set(input, canonical);
        }

        var errors = canonical!.Diagnostics.Select(PresentError).ToArray();

        var shadowings =
            canonical.Diagnostics.Where(diagnostic => diagnostic.Kind is ResolutionKind.Present)
            .GroupBy(diagnostic => diagnostic.Query.Name, StringComparer.Ordinal)
            .ToImmutableDictionary(
                group => group.Key,
                group => new ShadowingLocation(
                    RequiredNameRange(group.First().Path),
                    [GetDeclarationName(declaration.Value)]),
                StringComparer.Ordinal);

        var presentedDeclaration = declaration;

        if (includeConcretePresentation)
        {
            var rebound =
                RebindReferenceSlots(
                    canonical.Syntax,
                    slot => slots[slot].Reference.Namespaces);

            presentedDeclaration =
                ConcreteProjection.Reify(
                    rebound,
                    canonical,
                    declaration,
                    preservePrefixOperators: allowUnboundQualifiedReferences);
        }

        return
            new(
                canonical,
                slots,
                new(
                    presentedDeclaration,
                    errors,
                    shadowings),
                transformed,
                declaration.Value is Declaration.ChoiceTypeDeclaration &&
                context.CurrentModuleName is ["String"] &&
                GetDeclarationName(declaration.Value) is "String"
                ?
                "String"
                :
                declaration.Value is Declaration.ChoiceTypeDeclaration &&
                context.CurrentModuleName is ["Char"] && GetDeclarationName(declaration.Value) is "Char"
                ?
                "Char"
                :
                "",
                answers.All(answer => answer.Kind is not ResolutionKind.DeferredQualified));

        ResolutionAnswer Resolve(NameQuery query)
        {
            if (query.Kind is QueryKind.ModuleBinding)
            {
                return
                    new(
                        query,
                        context.ContainsModuleDeclaration(query.Name) ? ResolutionKind.Present : ResolutionKind.Absent);
            }

            var type = query.Kind is QueryKind.Type;
            IReadOnlyList<string> module;
            var symbol = query.Name;

            if (query.Kind is QueryKind.Operator)
            {
                if (!context.OperatorToFunction.TryGetValue(query.Name, out var function))
                    return new(query, ResolutionKind.MissingName);

                if (!context.ContainsModuleDeclaration(query.Name) &&
                    context.GetImport(false, query.Name) is { Count: > 1 })
                {
                    return new(query, ResolutionKind.Ambiguous);
                }

                module = function.ModuleName;
                symbol = function.FunctionName;
            }
            else if (query.Qualifier.Length is 0)
            {
                if (context.ModuleDeclarations(type).Contains(query.Name))
                    module = context.CurrentModuleName;

                else if (context.GetImport(type, query.Name) is { Count: > 0 } imports)
                {
                    if (imports.Count > 1)
                        return new(query, ResolutionKind.Ambiguous);

                    module = imports[0];
                }
                else
                    return new(query, ResolutionKind.MissingName);
            }
            else if (query.Qualifier is "Self")
                module = context.CurrentModuleName;

            else if (frozen)
                module = query.Qualifier.Split('.');

            else if (context.AliasMap.TryGetValue(
                (type ? "type:" : "value:") + query.Qualifier + "." + query.Name,
                out var exported))
            {
                module = exported;
            }
            else if (query.Qualifier is "Basics" or "Debug" or "Pine_kernel" or "Pine_builtin" ||
                query.Qualifier is "List" && query.Name is "List")
            {
                module = query.Qualifier.Split('.');
            }
            else
            {
                var imported = context.AliasMap.GetValueOrDefault("module:" + query.Qualifier);

                if (allowUnboundQualifiedReferences)
                    module = imported ?? query.Qualifier.Split('.');

                else
                {
                    if (imported is null)
                        return new(query, ResolutionKind.UnimportedQualifier);

                    var target = DeclQualifiedName.Create(imported, symbol);
                    targets[query] = target;
                    return new(query, Availability(context.LookupAvailability!(target, type)));
                }
            }

            var reference = DeclQualifiedName.Create(module, symbol);
            targets[query] = reference;
            var resolution = context.LookupSymbol!(reference, type);

            switch (resolution)
            {
                case SymbolResolution.Native:
                    return new(query, ResolutionKind.Native, Symbol: symbol, NativeModule: string.Join(".", module));

                case SymbolResolution.Declaration resolved:
                    return
                        new(
                            query,
                            ResolutionKind.Declaration,
                            Slot(new(reference, resolved.Owner, [resolved.Owner])),
                            symbol);

                case SymbolResolution.TypeOnly typeOnly:
                    var shape = interfaceShape(reference, type);

                    return
                        new(
                            query,
                            ResolutionKind.TypeOnly,
                            Slot(new(reference, null, typeOnly.Dependencies, shape)),
                            symbol,
                            Interface: shape);

                case SymbolResolution.Ambiguous:
                    return new(query, ResolutionKind.Ambiguous);

                case SymbolResolution.Missing missing:
                    if (allowUnboundQualifiedReferences)
                        return new(query, ResolutionKind.DeferredQualified, Slot(new(reference, null, [])), symbol);

                    return new(query, Availability(missing.Availability));

                default:
                    throw new NotImplementedException(
                        nameof(PrepareUnitDeclaration) + " does not handle resolution: " + resolution.GetType().Name);
            }
        }

        int Slot(SourceSlot slot)
        {
            // Constructor and type references share their owning declaration but retain distinct symbols.
            var identity = slot.Owner ?? slot.Reference;

            if (slotIndices.TryGetValue(identity, out var existing))
                return existing;

            var index = slots.Count;
            slots.Add(slot);
            slotIndices.Add(identity, index);
            return index;
        }

        Range RequiredNameRange(DeclarationPath path) =>
            SourceLookup.NameRangeAtNodePath(declaration, path) ??
            throw new InvalidOperationException("A canonicalization diagnostic has no matching source path.");

        CanonicalizationError PresentError(SyntaxDiagnostic diagnostic)
        {
            var query = diagnostic.Query;
            var range = RequiredNameRange(diagnostic.Path);

            if (diagnostic.Kind is ResolutionKind.Present)
                return new CanonicalizationError.NamingClash(range, query.Name);

            if (diagnostic.Kind is ResolutionKind.Ambiguous)
            {
                var imports = context.GetImport(query.Kind is QueryKind.Type, query.Name) ?? [];

                return
                    new CanonicalizationError.AmbiguousImport(
                        range,
                        query.Name,
                        [.. imports.Select(module => string.Join(".", module))]);
            }

            var target = targets.GetValueOrDefault(query);
            var name = (query.Qualifier.Length is 0 ? "" : query.Qualifier + ".") + query.Name;
            var kind = query.Kind is QueryKind.Type ? "type" : "value";

            var detail =
                diagnostic.Kind switch
                {
                    ResolutionKind.UnimportedQualifier =>
                    $"Qualifier '{query.Qualifier}' is not an explicit or implicit import in this source scope. Add the required import or correct the qualifier.",

                    ResolutionKind.Private =>
                    $"Module '{string.Join(".", target!.Namespaces)}' declares {kind} '{query.Name}', but does not expose it. Correct the reference or the declaring module's exposing list.",

                    ResolutionKind.WrongNamespace =>
                    $"'{target}' exists in the {(query.Kind is QueryKind.Type ? "value" : "type")} namespace, not the {kind} namespace.",

                    ResolutionKind.MissingModule =>
                    $"Module '{string.Join(".", target!.Namespaces)}' is unavailable in the supplied sources. Check the import, declared dependencies, and configured package replacements.",

                    _ =>
                    target is null
                    ?
                    $"No local binding, {kind} declaration, or exposed import provides '{query.Name}'."
                    :
                    $"The supplied module '{string.Join(".", target.Namespaces)}' has no {kind} declaration named '{query.Name}'. Check the spelling and the API provided by the selected package or replacement."
                };

            return
                new CanonicalizationError.UnresolvedReference(
                    range,
                    query.Qualifier is "Self" ? string.Join(".", context.CurrentModuleName) + "." + query.Name : name)
                {
                    Target = target,
                    IsTypeReference = query.Kind is QueryKind.Type,
                    ResolutionDetail = detail
                };
        }
    }

    internal static Abstract.Declaration RebindReferenceSlots(
        Abstract.Declaration syntax,
        Func<int, IReadOnlyList<string>> getNamespace) =>
        UnitCanonicalization.MapNames(
            syntax,
            (name, _) =>
            UnitCanonicalization.ReferenceSlot(name.Namespaces) is { } slot
            ?
            DeclQualifiedName.Create(getNamespace(slot), name.DeclName)
            :
            name,
            mayRewriteNamespace: UnitCanonicalization.IsReferenceSlotNamespace,
            mayRewriteOperator: UnitCanonicalization.IsReferenceSlotFullName);

    private static ResolutionKind Availability(SymbolAvailability availability) =>
        availability switch
        {
            SymbolAvailability.Declared => ResolutionKind.Private,
            SymbolAvailability.OtherNamespace => ResolutionKind.WrongNamespace,
            SymbolAvailability.MissingModule => ResolutionKind.MissingModule,
            SymbolAvailability.MissingName => ResolutionKind.MissingName,

            _ =>
            throw new NotImplementedException("Unknown symbol availability: " + availability)
        };

    private static IReadOnlyDictionary<DeclQualifiedName, UnitExport> CreateDemandUnitExports(
        IReadOnlyDictionary<DeclQualifiedName, UnitPreparation> preparations,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<DeclQualifiedName>> dependencies,
        DeclarationUnitCache storage) =>
        new DemandUnitExports(preparations, dependencies, storage);

    private sealed class DemandUnitExports(
        IReadOnlyDictionary<DeclQualifiedName, UnitPreparation> preparations,
        IReadOnlyDictionary<DeclQualifiedName, IReadOnlyList<DeclQualifiedName>> dependencies,
        DeclarationUnitCache storage)
        : IReadOnlyDictionary<DeclQualifiedName, UnitExport>
    {
        private readonly System.Threading.Lock _gate = new();

        private readonly Dictionary<DeclQualifiedName, int> _indices = [];

        private readonly Dictionary<DeclQualifiedName, int> _low = [];

        private readonly Stack<DeclQualifiedName> _stack = new();

        private readonly HashSet<DeclQualifiedName> _active = [];

        private readonly Dictionary<DeclQualifiedName, UnitExport> _exports = [];

        private int _nextIndex;

        private bool _completedAll;

        public UnitExport this[DeclQualifiedName key] =>
            TryGetValue(key, out var value)
            ?
            value
            :
            throw new KeyNotFoundException($"Declaration '{key.FullName}' has no SCC unit export.");

        public IEnumerable<DeclQualifiedName> Keys
        {
            get
            {
                EnsureAll();
                return _exports.Keys;
            }
        }

        public IEnumerable<UnitExport> Values
        {
            get
            {
                EnsureAll();
                return _exports.Values;
            }
        }

        public int Count
        {
            get
            {
                EnsureAll();
                return _exports.Count;
            }
        }

        public bool ContainsKey(DeclQualifiedName key) => TryGetValue(key, out _);

        public bool TryGetValue(
            DeclQualifiedName key,
            [System.Diagnostics.CodeAnalysis.MaybeNullWhen(false)] out UnitExport value)
        {
            if (!preparations.ContainsKey(key))
            {
                value = null;
                return false;
            }

            lock (_gate)
            {
                if (!_indices.ContainsKey(key))
                    Visit(key);

                return _exports.TryGetValue(key, out value);
            }
        }

        public IEnumerator<KeyValuePair<DeclQualifiedName, UnitExport>> GetEnumerator()
        {
            EnsureAll();
            return _exports.GetEnumerator();
        }

        System.Collections.IEnumerator System.Collections.IEnumerable.GetEnumerator() => GetEnumerator();

        private void EnsureAll()
        {
            if (_completedAll)
                return;

            lock (_gate)
            {
                if (_completedAll)
                    return;

                foreach (var name in preparations.Keys.Order())
                {
                    if (!_indices.ContainsKey(name))
                        Visit(name);
                }

                _completedAll = true;
            }
        }

        private void Visit(DeclQualifiedName name)
        {
            _indices.Add(name, _nextIndex);
            _low.Add(name, _nextIndex++);
            _stack.Push(name);
            _active.Add(name);

            foreach (var dependency in dependencies[name])
            {
                if (!preparations.ContainsKey(dependency))
                    continue;

                if (!_indices.TryGetValue(dependency, out var dependencyIndex))
                {
                    Visit(dependency);
                    _low[name] = Math.Min(_low[name], _low[dependency]);
                }
                else if (_active.Contains(dependency))
                    _low[name] = Math.Min(_low[name], dependencyIndex);
            }

            if (_low[name] != _indices[name])
                return;

            var members = new List<DeclQualifiedName>();
            DeclQualifiedName member;

            do
            {
                member = _stack.Pop();
                _active.Remove(member);
                members.Add(member);
            }
            while (!member.Equals(name));

            if (members.Count > 1)
            {
                members =
                    [
                    .. members.OrderBy(item => item.DeclName, StringComparer.Ordinal)
                    .ThenBy(
                        item => Abstract.ElmSyntaxAbstractBinary.ComputeHash(preparations[item].Canonical.Syntax),
                        s_syntaxHashOrder)
                    ];
            }

            var localSlots = new Dictionary<DeclQualifiedName, int>(members.Count);

            for (var slot = 0; slot < members.Count; slot++)
                localSlots.Add(members[slot], slot);

            for (var i = 0; i < members.Count; i++)
            {
                var item = members[i];

                if (preparations[item].Canonical.Diagnostics.Count > 0 || !preparations[item].Closed)
                    return;

                var itemDeps = dependencies[item];

                for (var j = 0; j < itemDeps.Count; j++)
                {
                    var dependency = itemDeps[j];

                    if (!localSlots.ContainsKey(dependency) && !_exports.ContainsKey(dependency))
                        return;
                }
            }

            if (members.Count > 1)
            {
                var firstModule = string.Join(".", members[0].Namespaces);

                for (var i = 1; i < members.Count; i++)
                {
                    if (string.Join(".", members[i].Namespaces) != firstModule)
                        throw new ArgumentException("Elm recursion cannot cross module boundaries.");
                }
            }

            var syntax = ImmutableDictionary.CreateBuilder<string, Abstract.Declaration>(StringComparer.Ordinal);
            var values = ImmutableDictionary.CreateBuilder<DeclQualifiedName, SccModel>();
            var types = ImmutableDictionary.CreateBuilder<DeclQualifiedName, TypeSccModel>();
            var qualifiers = new Dictionary<DeclQualifiedName, string[]>();

            string[] QualifierNamespace(DeclQualifiedName owner)
            {
                if (!qualifiers.TryGetValue(owner, out var qualifierNs))
                {
                    var index = qualifiers.Count;

                    qualifierNs =
                        (uint)index < (uint)s_dependencyNamespaces.Length
                        ?
                        s_dependencyNamespaces[index]
                        :
                        ["Dependency", "D" + index];

                    qualifiers.Add(owner, qualifierNs);
                }

                return qualifierNs;
            }

            foreach (var item in members)
            {
                var preparation = preparations[item];

                syntax.Add(
                    item.DeclName,
                    UnitCanonicalization.MapNames(
                        preparation.Canonical.Syntax,
                        (reference, isType) =>
                        {
                            if (UnitCanonicalization.ReferenceSlot(reference.Namespaces) is not { } slot)
                                return reference;

                            var source = preparation.Slots[slot];

                            if (source.Owner is not null && localSlots.ContainsKey(source.Owner))
                                return DeclQualifiedName.CreateOwned([], reference.DeclName);

                            var owner = source.Owner ?? source.Reference;
                            var key = DeclQualifiedName.CreateOwned(QualifierNamespace(owner), reference.DeclName);

                            var target =
                                source.Owner is not null
                                ?
                                _exports[source.Owner].Unit
                                :
                                BuildInterface(
                                    source.Interface ??
                                    throw new InvalidOperationException("Type-only binding has no interface shape."),
                                    storage);

                            if (isType)
                            {
                                types[key] =
                                    target is SccModel.TypeScc type
                                    ?
                                    type.Value
                                    :
                                    throw new ArgumentException("A type reference cannot select a value SCC.");
                            }
                            else
                                values[key] = target;

                            return key;
                        },
                        mayRewriteNamespace: UnitCanonicalization.IsReferenceSlotNamespace,
                        mayRewriteOperator: UnitCanonicalization.IsReferenceSlotFullName));
            }

            var intrinsics = ImmutableDictionary.CreateBuilder<string, string>(StringComparer.Ordinal);

            for (var i = 0; i < members.Count; i++)
            {
                var item = members[i];

                if (preparations[item].Intrinsic.Length > 0)
                    intrinsics.Add(item.DeclName, preparations[item].Intrinsic);
            }

            var unit =
                SccGraph.Create(
                    syntax.ToImmutable(),
                    values.ToImmutable(),
                    types.ToImmutable(),
                    intrinsics.ToImmutable(),
                    storage);

            foreach (var own in members)
                _exports.Add(own, new(unit, own.DeclName));
        }
    }

    private static SccModel BuildInterface(InterfaceDefinition definition, DeclarationUnitCache storage)
    {
        var types = ImmutableDictionary.CreateBuilder<DeclQualifiedName, TypeSccModel>();

        for (var index = 0; index < definition.Nominals.Count; index++)
        {
            var shape = definition.Nominals[index];
            var syntax = InterfaceShapes.OpaqueType(shape.Name, shape.Arity).Syntax;

            var unit =
                SccGraph.Create(
                    ImmutableDictionary<string, Abstract.Declaration>.Empty.Add(shape.Name, syntax),
                    [],
                    [],
                    [],
                    storage);

            types.Add(DeclQualifiedName.Create(["Nominal", "T" + index], shape.Name), ((SccModel.TypeScc)unit).Value);
        }

        var linked =
            UnitCanonicalization.MapNames(
                definition.Syntax,
                name => name.Namespaces is ["PineNominal", var nominal]
                ?
                DeclQualifiedName.Create(["Nominal", nominal], name.DeclName)
                :
                name);

        var member =
            ElmCompiler.GetDeclarationName(linked) ??
            throw new InvalidOperationException("An interface declaration must have a name.");

        return
            SccGraph.Create(
                ImmutableDictionary<string, Abstract.Declaration>.Empty.Add(member, linked),
                [],
                types.ToImmutable(),
                [],
                storage);
    }
}
