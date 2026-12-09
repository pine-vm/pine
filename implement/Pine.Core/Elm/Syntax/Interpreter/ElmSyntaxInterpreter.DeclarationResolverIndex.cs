using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.Syntax.Abstract;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.Elm.Syntax.Interpreter;

public partial class ElmSyntaxInterpreter
{
    /// <summary>
    /// Resolver indexes are derived once per prepared declaration dictionary. Callers must treat
    /// a dictionary as immutable after passing it to the interpreter; mutating the same instance
    /// later does not invalidate its cached index.
    /// </summary>
    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration>,
        PreparedDeclarationResolverIndex>
        s_declarationResolverIndexes = [];

    private static PreparedDeclarationResolverIndex GetDeclarationResolverIndex(
        IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations) =>
        s_declarationResolverIndexes.GetValue(
            declarations,
            static declarationsToIndex => new PreparedDeclarationResolverIndex(declarationsToIndex));

    private readonly record struct QualifiedCallableName(
        IReadOnlyList<string> Namespaces,
        string Name)
    {
        public bool Equals(QualifiedCallableName other) =>
            QualifiedCallableNameComparer.Instance.Equals(this, other);

        public override int GetHashCode() =>
            QualifiedCallableNameComparer.Instance.GetHashCode(this);
    }

    private sealed class QualifiedCallableNameComparer : IEqualityComparer<QualifiedCallableName>
    {
        public static QualifiedCallableNameComparer Instance { get; } = new();

        public bool Equals(QualifiedCallableName left, QualifiedCallableName right) =>
            left.Name == right.Name &&
            NamespacesEqual(left.Namespaces, right.Namespaces);

        public int GetHashCode(QualifiedCallableName value)
        {
            var hash = new System.HashCode();

            hash.Add(value.Name, System.StringComparer.Ordinal);

            for (var index = 0; index < value.Namespaces.Count; index++)
                hash.Add(value.Namespaces[index], System.StringComparer.Ordinal);

            return hash.ToHashCode();
        }
    }

    private abstract record DeclarationResolverCandidate(
        DeclQualifiedName DeclarationName)
    {
        public sealed record Function(
            DeclQualifiedName DeclarationName,
            PreparedFunctionImplementation Implementation)
            : DeclarationResolverCandidate(DeclarationName)
        {
            public ApplicationResolution.ContinueWithFunction Resolution { get; } =
                new(Implementation, DeclarationName);
        }

        public sealed record RecordAlias(
            DeclQualifiedName DeclarationName,
            IReadOnlyList<(string FieldName, PineValue FieldNameValue)> Fields)
            : DeclarationResolverCandidate(DeclarationName);

        public sealed record ChoiceConstructor(
            DeclQualifiedName DeclarationName,
            ValueConstructor Constructor)
            : DeclarationResolverCandidate(DeclarationName)
        {
            public PineValueInProcess TagNameValue { get; } = PineValueInProcess.Create(Constructor.NameValue);

            public PineValueInProcess? ZeroArgValue { get; } =
                Constructor.Arguments.Count is not 0
                ?
                null
                :
                Constructor.Name switch
                {
                    "True" => PineValueInProcess.KernelTrueValue,
                    "False" => PineValueInProcess.KernelFalseValue,

                    _ =>
                    ElmValueInProcess.CreateChoice(PineValueInProcess.Create(Constructor.NameValue), [])
                };
        }
    }

    private sealed class PreparedDeclarationResolverIndex
    {
        private readonly IReadOnlyDictionary<
            QualifiedCallableName,
            IReadOnlyList<DeclarationResolverCandidate>>
            _candidatesByQualifiedName;

        private readonly IReadOnlyDictionary<
            string,
            IReadOnlyList<DeclarationResolverCandidate>>
            _candidatesBySimpleName;

        public PreparedDeclarationResolverIndex(
            IReadOnlyDictionary<DeclQualifiedName, PreparedDeclaration> declarations)
        {
            var qualified =
                new Dictionary<
                    QualifiedCallableName,
                    List<DeclarationResolverCandidate>>(
                    QualifiedCallableNameComparer.Instance);

            var simple =
                new Dictionary<string, List<DeclarationResolverCandidate>>(
                    System.StringComparer.Ordinal);

            foreach (var (declarationName, declaration) in declarations)
            {
                switch (declaration)
                {
                    case PreparedDeclaration.FunctionDeclaration functionDeclaration:
                        AddCandidate(
                            functionDeclaration.Function.Declaration.Name,
                            new DeclarationResolverCandidate.Function(
                                declarationName,
                                functionDeclaration.Function.Declaration));

                        break;

                    case PreparedDeclaration.AliasDeclaration aliasDeclaration:
                        if (aliasDeclaration.TypeAlias.TypeAnnotation
                            is TypeAnnotation.Record recordAnnotation)
                        {
                            AddCandidate(
                                aliasDeclaration.TypeAlias.Name,
                                new DeclarationResolverCandidate.RecordAlias(
                                    declarationName,
                                    Fields:
                                    [
                                    .. recordAnnotation.RecordDefinition.Fields.Select(
                                        field => (field.FieldName, field.FieldNameValue))
                                    ]));
                        }

                        break;

                    case PreparedDeclaration.ChoiceTypeDeclaration choiceTypeDeclaration:
                        foreach (var constructor in choiceTypeDeclaration.TypeDeclaration.Constructors)
                        {
                            AddCandidate(
                                constructor.Name,
                                new DeclarationResolverCandidate.ChoiceConstructor(
                                    declarationName,
                                    constructor));
                        }

                        break;

                    case PreparedDeclaration.PortDeclaration:
                    case PreparedDeclaration.InfixDeclaration:
                        break;

                    default:
                        throw new System.NotImplementedException(
                            "PreparedDeclarationResolverIndex does not handle declaration variant: " +
                            declaration.GetType().Name);
                }
            }

            _candidatesByQualifiedName =
                qualified.ToDictionary(
                    entry => entry.Key,
                    entry => (IReadOnlyList<DeclarationResolverCandidate>)entry.Value,
                    QualifiedCallableNameComparer.Instance);

            _candidatesBySimpleName =
                simple.ToDictionary(
                    entry => entry.Key,
                    entry => (IReadOnlyList<DeclarationResolverCandidate>)entry.Value,
                    System.StringComparer.Ordinal);

            void AddCandidate(
                string callableName,
                DeclarationResolverCandidate candidate)
            {
                var qualifiedName =
                    new QualifiedCallableName(
                        candidate.DeclarationName.Namespaces,
                        callableName);

                if (!qualified.TryGetValue(qualifiedName, out var qualifiedCandidates))
                {
                    qualifiedCandidates = [];
                    qualified.Add(qualifiedName, qualifiedCandidates);
                }

                qualifiedCandidates.Add(candidate);

                if (!simple.TryGetValue(callableName, out var simpleCandidates))
                {
                    simpleCandidates = [];
                    simple.Add(callableName, simpleCandidates);
                }

                simpleCandidates.Add(candidate);
            }
        }

        public ApplicationResolution? Resolve(
            Application application,
            IReadOnlyList<string>? requiredNamespaces)
        {
            if (!TryResolveDirect(
                application.FunctionName,
                application.Arguments,
                requiredNamespaces,
                out var resolvedValue,
                out var continueWithFunction))
            {
                return null;
            }

            return
                continueWithFunction is not null
                ?
                continueWithFunction
                :
                new ApplicationResolution.Resolved(resolvedValue!);
        }

        public bool TryResolveDirect(
            DeclQualifiedName functionName,
            IReadOnlyList<PineValueInProcess> arguments,
            IReadOnlyList<string>? requiredNamespaces,
            out PineValueInProcess? resolvedValue,
            out ApplicationResolution.ContinueWithFunction? continueWithFunction)
        {
            var requestedName = functionName.DeclName;
            var requestedNamespaces = functionName.Namespaces;

            var effectiveRequiredNamespaces =
                requestedNamespaces.Count is not 0
                ?
                requestedNamespaces
                :
                requiredNamespaces;

            IReadOnlyList<DeclarationResolverCandidate>? candidates;

            if (effectiveRequiredNamespaces is not null)
            {
                if (!_candidatesByQualifiedName.TryGetValue(
                    new QualifiedCallableName(effectiveRequiredNamespaces, requestedName),
                    out candidates))
                {
                    resolvedValue = null;
                    continueWithFunction = null;
                    return false;
                }
            }
            else if (!_candidatesBySimpleName.TryGetValue(requestedName, out candidates))
            {
                resolvedValue = null;
                continueWithFunction = null;
                return false;
            }

            for (var index = 0; index < candidates.Count; index++)
            {
                if (TryResolveCandidateDirect(
                    arguments,
                    candidates[index],
                    out resolvedValue,
                    out continueWithFunction))
                {
                    return true;
                }
            }

            resolvedValue = null;
            continueWithFunction = null;
            return false;
        }

        private static bool TryResolveCandidateDirect(
            IReadOnlyList<PineValueInProcess> arguments,
            DeclarationResolverCandidate candidate,
            out PineValueInProcess? resolvedValue,
            out ApplicationResolution.ContinueWithFunction? continueWithFunction)
        {
            switch (candidate)
            {
                case DeclarationResolverCandidate.Function function:
                    resolvedValue = null;
                    continueWithFunction = function.Resolution;
                    return true;

                case DeclarationResolverCandidate.RecordAlias recordAlias:
                    {
                        if (recordAlias.Fields.Count == arguments.Count)
                        {
                            var fields =
                                new List<(string FieldName, PineValue FieldNameValue, PineValueInProcess FieldValue)>(
                                    recordAlias.Fields.Count);

                            for (var i = 0; i < recordAlias.Fields.Count; i++)
                            {
                                fields.Add(
                                    (recordAlias.Fields[i].FieldName,
                                    recordAlias.Fields[i].FieldNameValue,
                                    arguments[i]));
                            }

                            resolvedValue = BuildRecordValue([.. fields.OrderBy(f => f.FieldName)]);
                            continueWithFunction = null;
                            return true;
                        }

                        if (arguments.Count < recordAlias.Fields.Count)
                        {
                            resolvedValue =
                                new ElmRecordTypeConstructorInProcess(
                                    typeName: recordAlias.DeclarationName,
                                    fieldNames: [.. recordAlias.Fields],
                                    arguments: [.. arguments]);

                            continueWithFunction = null;
                            return true;
                        }

                        resolvedValue = null;
                        continueWithFunction = null;
                        return false;
                    }

                case DeclarationResolverCandidate.ChoiceConstructor choiceConstructor:
                    {
                        var constructor = choiceConstructor.Constructor;
                        var constructorArity = constructor.Arguments.Count;

                        if (constructorArity == arguments.Count)
                        {
                            resolvedValue =
                                choiceConstructor.ZeroArgValue ??
                                BuildTaggedValue(choiceConstructor.TagNameValue, arguments);

                            continueWithFunction = null;
                            return true;
                        }

                        if (arguments.Count < constructorArity)
                        {
                            resolvedValue =
                                new ElmChoiceTagConstructorInProcess(
                                    typeName: choiceConstructor.DeclarationName,
                                    tagName: constructor.Name,
                                    totalArity: constructorArity,
                                    arguments: [.. arguments]);

                            continueWithFunction = null;
                            return true;
                        }

                        resolvedValue = null;
                        continueWithFunction = null;
                        return false;
                    }

                default:
                    throw new System.NotImplementedException(
                        "TryResolveCandidateDirect does not handle candidate variant: " +
                        candidate.GetType().Name);
            }
        }
    }
}
