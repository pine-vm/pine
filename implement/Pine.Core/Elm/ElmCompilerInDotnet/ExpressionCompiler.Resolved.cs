using Pine.Core.CodeGen.Pine;
using Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Linq;

using IR = Pine.Core.Elm.ElmCompilerInDotnet.IntermediateRepresentation;

using PineExpression = Pine.Core.PineLanguage.Expression;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

public partial class ExpressionCompiler
{
    internal static Result<CompilationError, PineExpression> CompileResolvedReference(
        Reference reference, ExpressionCompilationContext context) =>
        reference switch
        {
            Reference.Local local =>
            context.TryGetLocalBinding(local.Binding) is { } value
            ?
            value
            :
            context.TryGetParameterIndex(local.Binding) is { } index
            ?
            BuiltinHelpers.BuildPathToParameter(index)
            :
            new CompilationError.UnresolvedReference(local.Binding.ToString(), context.CurrentModuleName),

            Reference.Function function => ResolvedFunctionValue(function.Id, context),
            Reference.Constructor constructor => CompileGlobalReference(constructor.Name, context),
            Reference.Native native => CompileGlobalReference(native.Name, context),

            _ =>
            throw new NotImplementedException(
                $"{nameof(CompileResolvedReference)} does not handle reference variant: {reference.GetType().Name}")
        };

    private static (PineExpression Body, PineExpression Environment) RecursiveTarget(
        FunctionId id, SccCompilationContext functions)
    {
        var index = functions.Layout.IndexOf(id);

        if (index < 0)
            throw new InvalidOperationException("A same-SCC reference is absent from the recursive member layout.");

        var environment = BuiltinHelpers.ApplyBuiltinHead(PineExpression.EnvironmentInstance);

        var body =
            functions.Layout.Count == 1
            ?
            environment
            :
            ExpressionBuilder.BuildExpressionForPathInExpression([index], environment);

        return (body, environment);
    }

    private static Result<CompilationError, PineExpression> ResolvedFunctionValue(
        FunctionId id,
        ExpressionCompilationContext context)
    {
        var functions = context.ResolvedFunctions;

        if (functions.MemberArities.TryGetValue(id, out var arity))
        {
            var (body, environment) = RecursiveTarget(id, functions);

            return
                arity is 0
                ?
                new PineExpression.Eval(body, PineExpression.ListInst([environment]))
                :
                FunctionValueBuilder.EmitCurriedFunctionTemplateWithLeadingArgsFromEncodedBodyExpression(
                    body,
                    arity,
                    [],
                    environment);
        }

        if (!functions.ExternalFunctions.TryGetValue(id, out var external))
            return new CompilationError.UnresolvedReference(id.SourceDeclaration.FullName, context.CurrentModuleName);

        return
            external.ParameterCount is 0
            ?
            new PineExpression.Eval(
                PineExpression.LitralInst(external.EncodedBody),
                PineExpression.ListInst([PineExpression.LitralInst(external.EnvironmentSlot)]))
            :
            PineExpression.LitralInst(
                external.DebugMode is DebugResultMode.Internal
                ?
                FunctionValueBuilder.BuildTemplateWithEnvironment(
                    external.EncodedBody,
                    external.ParameterCount,
                    external.EnvironmentSlot)
                :
                external.CompiledValue);
    }

    private static Result<CompilationError, PineExpression> CompileArgumentsForResolvedApplication(
        PineExpression function, IReadOnlyList<IR.Expression> arguments, ExpressionCompilationContext context)
    {
        var compiled = new List<PineExpression>();

        foreach (var argument in arguments)
        {
            var result = Compile(argument, context);

            if (result.IsErrOrNull() is { } error)
                return error;

            compiled.Add(result.Extract(error => throw new InvalidOperationException(error.ToString())));
        }

        return CompileGenericFunctionApplication(function, compiled);
    }

    private static Result<CompilationError, PineExpression> CompileResolvedApplication(
        FunctionId id,
        IReadOnlyList<IR.Expression> arguments,
        ExpressionCompilationContext context,
        bool supportsStructuralMembership = false)
    {
        var functions = context.ResolvedFunctions;

        if (functions.ExternalFunctions.TryGetValue(id, out var bitwise) && bitwise.CoreBitwiseOperation is not null &&
            ElmBitwiseLowering.TryLower(
                id,
                arguments,
                functions.ExternalFunctions,
                argument => Compile(argument, context))
                is { } wordChain)
        {
            return wordChain;
        }

        var compiled = new List<PineExpression>();

        foreach (var argument in arguments)
        {
            var result = Compile(argument, context);

            if (result.IsErrOrNull() is { } error)
                return error;

            compiled.Add(result.Extract(error => throw new InvalidOperationException(error.ToString())));
        }

        var sameScc = functions.MemberArities.TryGetValue(id, out var arity);
        CompiledCallable? external = null;

        if (!sameScc)
        {
            if (!functions.ExternalFunctions.TryGetValue(id, out external))
            {
                return
                    new CompilationError.UnresolvedReference(id.SourceDeclaration.FullName, context.CurrentModuleName);
            }

            arity = external.ParameterCount;
        }

        if (arity is 0)
            return ResolvedFunctionValue(id, context).Map(value => CompileGenericFunctionApplication(value, compiled));

        if (compiled.Count == arity &&
            external?.Membership is { } membership &&
            functions.MembershipOptimization is { } membershipOptimization &&
            (membership.UsesStructuralEquality || supportsStructuralMembership) &&
            (!membership.RequiresZeroIndex || MembershipLowering.IsZero(compiled[0])))
        {
            return MembershipLowering.Emit(compiled[^2], compiled[^1], context.ParseCache, membershipOptimization);
        }

        PineExpression body;
        PineExpression environment;

        if (sameScc)
        {
            (body, environment) = RecursiveTarget(id, functions);
        }
        else
        {
            body = PineExpression.LitralInst(external!.EncodedBody);
            environment = PineExpression.LitralInst(external.EnvironmentSlot);
        }

        if (compiled.Count < arity)
        {
            return
                FunctionValueBuilder.EmitCurriedFunctionTemplateWithLeadingArgsFromEncodedBodyExpression(
                    body,
                    arity,
                    compiled,
                    environment);
        }

        PineExpression application =
            new PineExpression.Eval(body, PineExpression.ListInst([environment, .. compiled.Take(arity)]));

        if (compiled.Count > arity)
            application = CompileGenericFunctionApplication(application, [.. compiled.Skip(arity)]);

        return application;
    }
}
