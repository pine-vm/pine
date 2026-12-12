using Pine.Core.CodeAnalysis;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Model = Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

public static partial class OptimizationOpportunityFinder
{
    /// <summary>
    /// Inventories residual generic Basics operations after compiler lowering, attributed to source declarations.
    /// </summary>
    public static ImmutableHashSet<Opportunity> FindResidualBasicsOpportunities(
        CompilationPipelineStageResults compilation)
    {
        var sourceNames = compilation.SourceFunctionIds.ToLookup(entry => entry.Value, entry => entry.Key);
        var result = ImmutableHashSet.CreateBuilder<Opportunity>();

        foreach (var (id, function) in compilation.CompilerProgram.Functions)
        {
            var names = sourceNames[new Model.FunctionId.Source(id.SourceDeclaration)];

            void Visit(Model.Expression expression)
            {
                switch (expression)
                {
                    case Model.Expression.ReferenceExpression { Reference: Model.Reference.Native { Name.Namespaces: ["Basics"] } native }
                    when s_basicsFunctionToCategory.TryGetValue(native.Name.DeclName, out var functionCategory):
                        Report(functionCategory, native.Name.DeclName);
                        break;

                    case Model.Expression.Operator op
                    when s_basicsOperatorToCategory.TryGetValue(op.Name, out var operatorCategory):
                        Report(operatorCategory, "(" + op.Name + ")");
                        break;

                    case Model.Expression.PrefixOperator prefix
                    when s_basicsOperatorToCategory.TryGetValue(prefix.Name, out var prefixCategory):
                        Report(prefixCategory, "(" + prefix.Name + ")");
                        break;

                    case Model.Expression.Negate:
                        Report(OpportunityCategory.BasicsArithmetic, "negate");
                        break;
                }

                foreach (var child in Model.ExpressionTransform.Children(expression))
                    Visit(child);
            }

            void Report(OpportunityCategory category, string description)
            {
                foreach (var name in names.DefaultIfEmpty(id.SourceDeclaration))
                    result.Add(new Opportunity(name, category, description));
            }

            Visit(function.Body);
        }

        return result.ToImmutable();
    }

    /// <summary>Inventories compiler-owned generic reads. Generated report names are assigned only at this output boundary.</summary>
    public static ImmutableHashSet<Opportunity> FindGenericRecordAccessOpportunities(
        Model.Program program,
        IReadOnlyCollection<DeclQualifiedName>? restrictToReachableFromEntryPoints = null,
        IReadOnlyDictionary<Model.Expression, GenericRecordOperationEvidence>? typeEvidence = null) =>
        FindGenericRecordOpportunities(
            program,
            restrictToReachableFromEntryPoints,
            typeEvidence,
            includeUpdates: false);

    private static ImmutableHashSet<Opportunity> FindGenericRecordOpportunities(
        Model.Program program,
        IReadOnlyCollection<DeclQualifiedName>? restrictToReachableFromEntryPoints,
        IReadOnlyDictionary<Model.Expression, GenericRecordOperationEvidence>? typeEvidence,
        bool includeUpdates)
    {
        var names = Model.DisplayNames.Create(program);
        HashSet<Model.FunctionId>? reachable = null;

        if (restrictToReachableFromEntryPoints is not null)
        {
            reachable = [];

            var pending =
                new Stack<Model.FunctionId>(
                    restrictToReachableFromEntryPoints.Select(name => new Model.FunctionId.Source(name)));

            while (pending.TryPop(out var id))
            {
                if (!reachable.Add(id) || !program.Functions.TryGetValue(id, out var function))
                    continue;

                foreach (var reference in Model.Compilation.References(function.Body).OfType<Model.Reference.Function>())
                    pending.Push(reference.Id);
            }
        }

        var result = ImmutableHashSet.CreateBuilder<Opportunity>();

        foreach (var (id, function) in program.Functions)
        {
            if (reachable is not null && !reachable.Contains(id))
                continue;

            var name =
                id is Model.FunctionId.Source source
                ?
                source.Name
                :
                DeclQualifiedName.Create(id.SourceDeclaration.Namespaces, names.Functions[id]);

            void Visit(Model.Expression expression)
            {
                if (expression is Model.Expression.RecordAccess access)
                    Report(OpportunityCategory.RecordAccess, access.FieldName, access);

                else if (expression is Model.Expression.RecordAccessor accessor)
                    Report(OpportunityCategory.RecordAccess, accessor.FieldName, accessor);

                else if (includeUpdates && expression is Model.Expression.RecordUpdate update)
                {
                    foreach (var field in update.Fields)
                        Report(OpportunityCategory.RecordUpdate, field.Name, update);
                }

                foreach (var child in Model.ExpressionTransform.Children(expression))
                    Visit(child);
            }

            void Report(OpportunityCategory category, string field, Model.Expression expression)
            {
                GenericRecordOperationEvidence? evidence = null;
                typeEvidence?.TryGetValue(expression, out evidence);

                result.Add(
                    new Opportunity(name, category, field)
                    {
                        TypeEvidence =
                        evidence is null ? null : new OpportunityTypeEvidence(SubjectType: evidence.SubjectType),
                        RecordOperationProvenance =
                        evidence?.Provenance ??
                        (expression is Model.Expression.RecordAccessor
                        ?
                        RecordOperationProvenance.RecordAccessFunctionEscaped
                        :
                        RecordOperationProvenance.UnknownRecordLayout)
                    });
            }

            Visit(function.Body);
        }

        return result.ToImmutable();
    }
}
