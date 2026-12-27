using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;
using Pine.Core.Functional;
using System;
using System.Collections.Generic;
using System.Linq;

using IR = Pine.Core.Elm.ElmCompilerInDotnet.IntermediateRepresentation;
using Model = Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;
using Expression = Pine.Core.PineLanguage.Expression;

namespace Pine.Core.Elm.ElmCompilerInDotnet;

public partial class ExpressionCompiler
{
    private static readonly FunctionId s_debugOperandOwner =
        new FunctionId.Source(DeclQualifiedName.Create(["$DebugResult"], "operand"));

    internal static bool MayInvokeDebugCallable(
        Model.Expression expression,
        IReadOnlyDictionary<FunctionId, Function> functions)
    {
        if (expression is Model.Expression.Application application)
        {
            if (application.Function is Model.Expression.ReferenceExpression { Reference: Reference.Function function })
            {
                if (application.Arguments.Count > functions[function.Id].Parameters.Count)
                    return true;
            }
            else if (application.Function is Model.Expression.ReferenceExpression { Reference: Reference.Native nativeRef })
            {
                if (NativeBasicsArity(nativeRef.Name) is { } arity && application.Arguments.Count > arity)
                    return true;
            }
            else if (application.Function is
                not Model.Expression.ReferenceExpression
                { Reference: Reference.Constructor })
            {
                return true;
            }
        }

        if (expression is Model.Expression.Operator { Name: "<|" or "|>" or "<<" or ">>" } ||
            expression is Model.Expression.PrefixOperator prefix && DebugOperatorArity(BasicsOperator(prefix.Name)) > 0 ||
            expression is Model.Expression.ReferenceExpression { Reference: Reference.Native native } &&
            native.Name.Namespaces is ["Basics"] && DebugOperatorArity(native.Name.DeclName) > 0)
        {
            return true;
        }

        return ExpressionTransform.Children(expression).Any(child => MayInvokeDebugCallable(child, functions));
    }

    internal static Result<CompilationError, Expression> CompileWithDebugResult(
        Model.Expression expression,
        ExpressionCompilationContext context,
        int frameSize)
    {
        switch (expression)
        {
            case Model.Expression.ReferenceExpression { Reference: Reference.Function function }:
                var (arity, returnsDebugResult) = GetDebugCallInfo(function.Id, context);

                return
                    ResolvedFunctionValue(function.Id, context).Map(
                        value => !returnsDebugResult
                        ?
                        DebugResult.Ok(value)
                        :
                        arity is 0
                        ?
                        value
                        :
                        DebugResult.Ok(DebugResult.Callable(value, arity)));

            case Model.Expression.ReferenceExpression { Reference: Reference.Native native }
            when DebugResult.IsTodo(native.Name):
                return
                    DebugResult.Ok(
                        DebugResult.Callable(
                            Expression.LitralInst(CoreLibraryModule.CoreDebug.Todo_FunctionValue()),
                            1));

            case Model.Expression.ReferenceExpression { Reference: Reference.Native native }
            when native.Name.Namespaces is ["Basics"] && DebugOperatorArity(native.Name.DeclName) > 0:
                return DebugResult.Ok(DebugOperator(native.Name.DeclName));

            case Model.Expression.PrefixOperator prefix when DebugOperatorArity(BasicsOperator(prefix.Name)) > 0:
                return DebugResult.Ok(DebugOperator(BasicsOperator(prefix.Name)));

            case Model.Expression.Operator { Name: "<|" or "|>" or "<<" or ">>" } operation:
                return
                    CompileDebugApplication(
                        new(
                            new Model.Expression.PrefixOperator(operation.Name),
                            new([operation.Left, operation.Right])),
                        context,
                        frameSize);

            case Model.Expression.Operator { Name: "&&" or "||" } operation:
                return CompileDebugBoolean(operation.Name is "&&", operation.Left, operation.Right, context, frameSize);

            case Model.Expression.Conditional conditional:
                return
                    CompileDebugConditional(
                        conditional.Condition,
                        conditional.Then,
                        conditional.Else,
                        context,
                        frameSize);

            case Model.Expression.Application application:
                return CompileDebugApplication(application, context, frameSize);

            case Model.Expression.Match match:
                return
                    Bind(
                        CompileWithDebugResult(match.Value, context, frameSize),
                        frameSize,
                        (value, size) => CompileDebugMatch(match, value, context, size));

            case Model.Expression.Let let:
                return CompileDebugLet(let, context, frameSize);

            case Model.Expression.PrefixOperator:
            case Model.Expression.Operator:
            case Model.Expression.ReferenceExpression:
            case Model.Expression.Literal:
            case Model.Expression.List:
            case Model.Expression.Record:
            case Model.Expression.RecordAccess:
            case Model.Expression.RecordAccessor:
            case Model.Expression.RecordUpdate:
            case Model.Expression.Project:
            case Model.Expression.Negate:
            case Model.Expression.Shader:
                return
                    WithOperands(
                        [.. ExpressionTransform.Children(expression)],
                        context,
                        frameSize,
                        (_, inner, _) =>
                        {
                            var index = 0;
                            var plain = ExpressionTransform.MapChildren(expression, _ => Operand(index++));
                            return Compile(ToIntermediateRepresentation.Convert(plain), inner).Map(DebugResult.Ok);
                        });

            case Model.Expression.Lambda:
                throw new InvalidOperationException("Lambdas must be lifted before IR emission.");

            default:
                throw new NotImplementedException(
                    $"{nameof(CompileWithDebugResult)} does not handle expression variant: {expression.GetType().Name}");
        }
    }

    private static Result<CompilationError, Expression> CompileDebugApplication(
        Model.Expression.Application application,
        ExpressionCompilationContext context,
        int frameSize)
    {
        if (application.Arguments.Count is 0)
            return new CompilationError.ApplicationTooFewArguments(1);

        var function = application.Function;
        var arguments = application.Arguments;

        if (arguments.Count is 2 &&
            (function is Model.Expression.PrefixOperator { Name: "&&" or "||" } ||
            function is
            Model.Expression.ReferenceExpression
            { Reference: Reference.Native { Name: { Namespaces: ["Basics"], DeclName: "and" or "or" } } }))
        {
            return
                CompileDebugBoolean(
                    function is Model.Expression.PrefixOperator { Name: "&&" } ||
                    function is
                    Model.Expression.ReferenceExpression { Reference: Reference.Native { Name.DeclName: "and" } },
                    arguments[0],
                    arguments[1],
                    context,
                    frameSize);
        }

        if (function is Model.Expression.ReferenceExpression identifier)
        {
            if (identifier.Reference is Reference.Function resolved)
            {
                var (arity, returnsDebugResult) = GetDebugCallInfo(resolved.Id, context);

                if (arity > 0 && arity <= arguments.Count)
                {
                    return
                        WithOperands(
                            [.. arguments.Take(arity)],
                            context,
                            frameSize,
                            (operands, inner, size) =>
                            {
                                var call = CompileResolvedApplication(resolved.Id, operands, inner);

                                return
                                    ApplyRemaining(
                                        returnsDebugResult ? call : call.Map(DebugResult.Ok),
                                        arity,
                                        size);
                            });
                }
            }
            else if (identifier.Reference is Reference.Native native && DebugResult.IsTodo(native.Name))
            {
                return
                    ApplyRemaining(
                        Bind(
                            CompileWithDebugResult(arguments[0], context, frameSize),
                            frameSize,
                            (message, _) => CoreLibraryModule.CoreDebug.Todo(message)),
                        1,
                        frameSize);
            }
            else if (identifier.Reference is Reference.Constructor ||
                identifier.Reference is Reference.Native global &&
                (global.Name.Namespaces is not ["Basics"] || DebugOperatorArity(global.Name.DeclName) is 0))
            {
                // Native Basics functions can return another function (for example identity).
                var nativeArity =
                    identifier.Reference is Reference.Native nativeIdentifier
                    ?
                    NativeBasicsArity(nativeIdentifier.Name)
                    :
                    null;

                var count = Math.Min(nativeArity ?? arguments.Count, arguments.Count);

                return
                    WithOperands(
                        [.. arguments.Take(count)],
                        context,
                        frameSize,
                        (operands, inner, size) => ApplyRemaining(
                            CompileApplication(
                                new IR.Expression.Application(
                                    ToIntermediateRepresentation.Convert(identifier),
                                    new(operands)),
                                inner).Map(DebugResult.Ok),
                            count,
                            size));
            }
        }

        return ApplyRemaining(CompileWithDebugResult(function, context, frameSize), 0, frameSize);

        Result<CompilationError, Expression> ApplyRemaining(
            Result<CompilationError, Expression> result, int index, int size)
        {
            if (index == arguments.Count)
                return result;

            return
                Bind(
                    result,
                    size,
                    (callable, functionSize) =>
                    Bind(
                        CompileWithDebugResult(arguments[index], context, functionSize),
                        functionSize,
                        (argument, argumentSize) =>
                        ApplyRemaining(DebugResult.Apply(callable, argument), index + 1, argumentSize)));
        }
    }

    private static (int arity, bool returnsDebugResult) GetDebugCallInfo(
        FunctionId id, ExpressionCompilationContext context)
    {
        if (context.ResolvedFunctions.MemberArities.TryGetValue(id, out var arity))
            return (arity, context.ResolvedFunctions.MembersReturnDebugResult);

        if (context.ResolvedFunctions.ExternalFunctions.TryGetValue(id, out var external))
            return (external.ParameterCount, external.DebugMode is not DebugResultMode.None);

        return (0, false); // The normal reference emitter reports unresolved references.
    }

    private static int? NativeBasicsArity(DeclQualifiedName name) =>
        name.Namespaces is ["Basics"]
        ?
        CoreLibraryModule.CoreBasics.GetBasicsFunctionInfo(name.DeclName)?.ParameterCount
        :
        null;

    private static Result<CompilationError, Expression> CompileDebugBoolean(
        bool and, Model.Expression left, Model.Expression right, ExpressionCompilationContext context, int frameSize)
    {
        var shortCircuit = new Model.Expression.Literal(EmitBooleanLiteral(!and));

        return
            CompileDebugConditional(
                left,
                and ? right : shortCircuit,
                and ? shortCircuit : right,
                context,
                frameSize);
    }

    private static Result<CompilationError, Expression> CompileDebugConditional(
        Model.Expression condition,
        Model.Expression trueBranch,
        Model.Expression falseBranch,
        ExpressionCompilationContext context,
        int frameSize) =>
        Bind(
            CompileWithDebugResult(condition, context, frameSize),
            frameSize,
            (value, size) =>
            CompileWithDebugResult(trueBranch, context, size).AndThen(
                whenTrue => CompileWithDebugResult(falseBranch, context, size).Map<Expression>(
                    whenFalse => Expression.ConditionalInst(value, falseBranch: whenFalse, trueBranch: whenTrue))));

    private static Result<CompilationError, Expression> CompileDebugMatch(
        Model.Expression.Match match, Expression value, ExpressionCompilationContext context, int frameSize)
    {
        var branches = match.Branches;

        if (branches.Count is 0)
            return new CompilationError.CaseExpressionNoPatterns();

        var result = DebugResult.Ok(Expression.EmptyList);

        for (var i = branches.Count - 1; i >= 0; i--)
        {
            var branch = branches[i];

            var body =
                CompileWithDebugResult(
                    branch.Body,
                    context.WithLocalBindings(PatternCompiler.ExtractPatternBindings(branch.Pattern, value)),
                    frameSize);

            if (body.IsErrOrNull() is { } error)
                return error;

            var selected = body.Extract(error => throw new InvalidOperationException(error.ToString()));

            var condition =
                match.IsExhaustive && i == branches.Count - 1
                ?
                null
                :
                PatternCompiler.CompilePatternCondition(branch.Pattern, value);

            result =
                condition is null
                ?
                selected
                :
                Expression.ConditionalInst(condition, falseBranch: result, trueBranch: selected);
        }

        return result;
    }

    private static Result<CompilationError, Expression> CompileDebugLet(
        Model.Expression.Let let, ExpressionCompilationContext context, int frameSize)
    {
        var declarations =
            let.Bindings.Select(
                (binding, index) =>
                (index,
                ExpressionTransform.PatternBindings(binding.Pattern).ToHashSet(),
                ExpressionTransform.FreeBindings(binding.Value))).ToList();

        return TopologicalSortDeclarations(declarations).AndThen(order => Next(order, 0, context, frameSize));

        Result<CompilationError, Expression> Next(
            IReadOnlyList<int> order, int index, ExpressionCompilationContext inner, int size)
        {
            if (index == order.Count)
                return CompileWithDebugResult(let.Body, inner, size);

            var binding = let.Bindings[order[index]];

            return
                Bind(
                    CompileWithDebugResult(binding.Value, inner, size),
                    size,
                    (value, nextSize) =>
                    Next(
                        order,
                        index + 1,
                        inner.WithLocalBindings(PatternCompiler.ExtractPatternBindings(binding.Pattern, value)),
                        nextSize));
        }
    }

    private static Result<CompilationError, Expression> WithOperands(
        IReadOnlyList<Model.Expression> operands,
        ExpressionCompilationContext context,
        int frameSize,
        Func<IReadOnlyList<IR.Expression>, ExpressionCompilationContext, int, Result<CompilationError, Expression>> build)
    {
        var bindings = new Dictionary<BindingId, Expression>();
        return Next(0, frameSize);

        Result<CompilationError, Expression> Next(int index, int size) =>
            index == operands.Count
            ?
            build(
                [.. Enumerable.Range(0, index).Select(i => ToIntermediateRepresentation.Convert(Operand(i)))],
                context.WithLocalBindings(bindings),
                size)
            :
            Bind(
                CompileWithDebugResult(operands[index], context, size),
                size,
                (value, nextSize) =>
                {
                    bindings.Add(new BindingId.Local(s_debugOperandOwner, index), value);
                    return Next(index + 1, nextSize);
                });
    }

    private static Model.Expression Operand(int index) =>
        new Model.Expression.ReferenceExpression(new Reference.Local(new BindingId.Local(s_debugOperandOwner, index)));

    private static Result<CompilationError, Expression> Bind(
        Result<CompilationError, Expression> compiled,
        int frameSize,
        Func<Expression, int, Result<CompilationError, Expression>> continuation) =>
        compiled.AndThen(
            result =>
            {
                if (DebugResult.GetKnownSuccess(result) is { } value)
                    return continuation(value, frameSize);

                // Append the result once without changing the parameter, SCC, or local binding paths.
                var slot = DebugResult.Item(Expression.EnvironmentInstance, frameSize);

                return
                    continuation(DebugResult.Payload(slot), frameSize + 1).Map(
                        next => DebugResult.WithValue(
                            BuiltinHelpers.ApplyBuiltinConcat(
                                [Expression.EnvironmentInstance, Expression.ListInst([result])]),
                            Expression.ConditionalInst(DebugResult.IsOk(slot), falseBranch: slot, trueBranch: next)));
            });

    private static string BasicsOperator(string name) =>
        name switch
        {
            "<|" => "apL",
            "|>" => "apR",
            "<<" => "composeL",
            ">>" => "composeR",

            _ =>
            name
        };

    private static int DebugOperatorArity(string name) =>
        name switch
        {
            "apL" or "apR" => 2,
            "composeL" or "composeR" => 3,

            _ =>
            0
        };

    private static Expression DebugOperator(string name)
    {
        var arity = DebugOperatorArity(name);
        var left = BuiltinHelpers.BuildPathToParameter(0);
        var right = BuiltinHelpers.BuildPathToParameter(1);
        var argument = BuiltinHelpers.BuildPathToParameter(2);

        var body =
            name switch
            {
                "apL" => DebugResult.Apply(left, right),
                "apR" => DebugResult.Apply(right, left),
                "composeL" => Compose(left, right),
                "composeR" => Compose(right, left),

                _ =>
                throw new ArgumentOutOfRangeException(nameof(name))
            };

        return
            DebugResult.Callable(
                FunctionValueBuilder.EmitCurriedFunctionTemplateWithLeadingArgs(body, arity, []),
                arity);

        Expression Compose(Expression outer, Expression inner) =>
            Bind(DebugResult.Apply(inner, argument), arity + 1, (value, _) => DebugResult.Apply(outer, value))
            .Extract(error => throw new InvalidOperationException(error.ToString()));
    }
}
