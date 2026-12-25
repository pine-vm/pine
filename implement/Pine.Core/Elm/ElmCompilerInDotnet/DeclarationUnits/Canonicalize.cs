using Pine.Core.CodeAnalysis;
using Pine.Core.Elm.ElmCompilerInDotnet.CompilerModel;
using Pine.Core.Elm.Syntax.Abstract;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Expression = Pine.Core.Elm.Syntax.Abstract.Expression;
using Pattern = Pine.Core.Elm.Syntax.Abstract.Pattern;

using static Pine.Core.Elm.Syntax.ElmSyntaxPath;

namespace Pine.Core.Elm.ElmCompilerInDotnet.DeclarationUnits;

/// <summary>Pure declaration-local syntax processing over explicit, anonymous resolution answers.</summary>
public static class Canonicalize
{
    /// <summary>Finds the lexical questions needed by the complete declaration, including unused lets.</summary>
    public static ValueList<NameQuery> Questions(Declaration syntax)
    {
        var collector = new QuestionCollector();
        collector.VisitDeclaration(syntax);
        return new(collector.Questions);
    }

    /// <summary>Transforms exactly one declaration. Dependency bodies are not inputs to this function.</summary>
    public static CanonicalDeclaration Apply(CanonicalizationInput input)
    {
        var worker = new Worker(input.Answers, input.PreserveOperators);
        var syntax = worker.RewriteDeclaration(input.Syntax);
        return new(syntax, new(worker.References), new(worker.Diagnostics), new(worker.Projections));
    }

    /// <summary>Rebinds resolved references without consulting any source scope.</summary>
    public static Declaration MapNames(Declaration syntax, Func<DeclQualifiedName, DeclQualifiedName> map) =>
        MapNames(syntax, (name, _) => map(name));

    /// <summary>Rebinds names with the namespace selected by each syntax context.</summary>
    public static Declaration MapNames(Declaration syntax, Func<DeclQualifiedName, bool, DeclQualifiedName> map) =>
        new NameMapper(map).MapDeclaration(syntax);

    internal static Declaration MapNames(
        Declaration syntax,
        Func<DeclQualifiedName, bool, DeclQualifiedName> map,
        Func<IReadOnlyList<string>, bool>? mayRewriteNamespace,
        Func<string, bool>? mayRewriteOperator) =>
        new NameMapper(map, mayRewriteNamespace, mayRewriteOperator).MapDeclaration(syntax);

    /// <summary>Rebinds names inside a pattern without wrapping it in a synthetic declaration.</summary>
    internal static Pattern MapPattern(
        Pattern pattern,
        Func<DeclQualifiedName, DeclQualifiedName> map,
        Func<IReadOnlyList<string>, bool>? mayRewriteNamespace = null) =>
        new NameMapper((name, _) => map(name), mayRewriteNamespace).MapPattern(pattern);

    /// <summary>Rebinds names inside a signature without wrapping it in a synthetic declaration.</summary>
    internal static Signature MapSignature(
        Signature signature,
        Func<DeclQualifiedName, DeclQualifiedName> map,
        Func<IReadOnlyList<string>, bool>? mayRewriteNamespace = null) =>
        new NameMapper((name, _) => map(name), mayRewriteNamespace).MapSignature(signature);

    private static readonly string[][] s_referenceSlotNamespaces = CreateReferenceSlotNamespaces(256);

    private static string[][] CreateReferenceSlotNamespaces(int count)
    {
        var table = new string[count][];

        for (var i = 0; i < count; i++)
            table[i] = ["PineReference", "R" + i];

        return table;
    }

    /// <summary>Temporary declaration-local references disappear when SCC dependencies are attached.</summary>
    public static DeclQualifiedName SlotName(int slot, string symbol) =>
        DeclQualifiedName.CreateOwned(
            (uint)slot < (uint)s_referenceSlotNamespaces.Length
            ?
            s_referenceSlotNamespaces[slot]
            :
            ["PineReference", "R" + slot],
            symbol);

    internal static bool IsReferenceSlotNamespace(IReadOnlyList<string> module) =>
        module.Count is 2 && module[0] == "PineReference";

    internal static bool IsReferenceSlotFullName(string fullName) =>
        fullName.StartsWith("PineReference.R", StringComparison.Ordinal);

    /// <summary>Recognizes an anonymous reference, not a source namespace.</summary>
    public static int? ReferenceSlot(IReadOnlyList<string> module)
    {
        if (module.Count is 2 && module[0] == "PineReference")
        {
            var slot = module[1];

            if (slot.Length > 1 && slot[0] is 'R' && int.TryParse(slot.AsSpan(1), out var index))
                return index;
        }

        return null;
    }

    private static string JoinModuleName(IReadOnlyList<string> moduleName) =>
        moduleName.Count switch
        {
            0 => "",
            1 => moduleName[0],

            _ =>
            string.Join(".", moduleName)
        };

    private sealed class QuestionCollector
    {
        private readonly HashSet<NameQuery> _seen = [];

        private readonly Dictionary<string, int> _scopeCounts = new(StringComparer.Ordinal);

        public List<NameQuery> Questions { get; } = [];

        private void Ask(NameQuery query)
        {
            if (_seen.Add(query))
                Questions.Add(query);
        }

        private bool InScope(string name) => _scopeCounts.TryGetValue(name, out var count) && count > 0;

        private void PushNames(List<string> names)
        {
            for (var index = 0; index < names.Count; index++)
            {
                var name = names[index];
                _scopeCounts[name] = _scopeCounts.GetValueOrDefault(name) + 1;
            }
        }

        private void PopNames(List<string> names)
        {
            for (var index = 0; index < names.Count; index++)
            {
                var name = names[index];
                var remaining = _scopeCounts[name] - 1;

                if (remaining is 0)
                    _scopeCounts.Remove(name);

                else
                    _scopeCounts[name] = remaining;
            }
        }

        private void Bind(string name, List<string> bound)
        {
            if (name is "_")
                return;

            Ask(new(QueryKind.ModuleBinding, "", name));
            bound.Add(name);
        }

        private void BindPattern(Pattern pattern, List<string> bound)
        {
            switch (pattern)
            {
                case Pattern.VarPattern variable:
                    Bind(variable.Name, bound);
                    break;

                case Pattern.RecordPattern record:
                    foreach (var field in record.Fields)
                        Bind(field.FieldName, bound);

                    break;

                case Pattern.TuplePattern tuple:
                    for (var index = 0; index < tuple.Elements.Count; index++)
                        BindPattern(tuple.Elements[index], bound);

                    break;

                case Pattern.ListPattern list:
                    for (var index = 0; index < list.Elements.Count; index++)
                        BindPattern(list.Elements[index], bound);

                    break;

                case Pattern.UnConsPattern cons:
                    BindPattern(cons.Head, bound);
                    BindPattern(cons.Tail, bound);
                    break;

                case Pattern.NamedPattern named:
                    for (var index = 0; index < named.Arguments.Count; index++)
                        BindPattern(named.Arguments[index], bound);

                    break;

                case Pattern.AsPattern alias:
                    BindPattern(alias.Pattern, bound);
                    Bind(alias.Name, bound);
                    break;

                case Pattern.AllPattern:
                case Pattern.UnitPattern:
                case Pattern.CharPattern:
                case Pattern.StringPattern:
                case Pattern.IntPattern:
                case Pattern.FloatPattern:
                    break;

                default:
                    throw new NotImplementedException(
                        nameof(BindPattern) + " does not handle pattern: " + pattern.GetType().Name);
            }
        }

        public void VisitDeclaration(Declaration declaration)
        {
            switch (declaration)
            {
                case Declaration.FunctionDeclaration function:
                    VisitFunction(function.Function);
                    break;

                case Declaration.AliasDeclaration alias:
                    VisitType(alias.TypeAlias.TypeAnnotation);
                    break;

                case Declaration.ChoiceTypeDeclaration choice:
                    for (var index = 0; index < choice.TypeDeclaration.Constructors.Count; index++)
                    {
                        var arguments = choice.TypeDeclaration.Constructors[index].Arguments;

                        for (var argumentIndex = 0; argumentIndex < arguments.Count; argumentIndex++)
                            VisitType(arguments[argumentIndex]);
                    }

                    break;

                case Declaration.PortDeclaration port:
                    VisitType(port.Signature.TypeAnnotation);
                    break;

                case Declaration.InfixDeclaration infix:
                    Ask(new(QueryKind.Value, "", infix.Infix.FunctionName));
                    break;

                default:
                    throw new NotImplementedException(
                        nameof(Declaration) + " does not handle declaration: " + declaration.GetType().Name);
            }
        }

        private void VisitFunction(FunctionStruct function)
        {
            var arguments = function.Declaration.Arguments;
            List<string>? parameters = null;

            if (arguments.Count > 0)
            {
                parameters = new List<string>(arguments.Count);

                for (var index = 0; index < arguments.Count; index++)
                    BindPattern(arguments[index], parameters);
            }

            if (function.Signature is { } signature)
                VisitType(signature.TypeAnnotation);

            for (var index = 0; index < arguments.Count; index++)
                VisitPattern(arguments[index]);

            if (parameters is { Count: > 0 })
            {
                PushNames(parameters);
                VisitExpression(function.Declaration.Expression);
                PopNames(parameters);
            }
            else
            {
                VisitExpression(function.Declaration.Expression);
            }
        }

        private void VisitType(TypeAnnotation type)
        {
            switch (type)
            {
                case TypeAnnotation.Typed typed:
                    Ask(new(QueryKind.Type, JoinModuleName(typed.ModuleName), typed.Name));

                    for (var index = 0; index < typed.TypeArguments.Count; index++)
                        VisitType(typed.TypeArguments[index]);

                    break;

                case TypeAnnotation.Tupled tuple:
                    for (var index = 0; index < tuple.TypeAnnotations.Count; index++)
                        VisitType(tuple.TypeAnnotations[index]);

                    break;

                case TypeAnnotation.FunctionTypeAnnotation function:
                    VisitType(function.ArgumentType);
                    VisitType(function.ReturnType);
                    break;

                case TypeAnnotation.Record record:
                    VisitRecordType(record.RecordDefinition);
                    break;

                case TypeAnnotation.GenericRecord record:
                    VisitRecordType(record.RecordDefinition);
                    break;

                case TypeAnnotation.GenericType:
                case TypeAnnotation.Unit:
                    break;

                default:
                    throw new NotImplementedException(
                        nameof(VisitType) + " does not handle type: " + type.GetType().Name);
            }
        }

        private void VisitRecordType(RecordDefinition record)
        {
            for (var index = 0; index < record.Fields.Count; index++)
                VisitType(record.Fields[index].FieldType);
        }

        private void VisitPattern(Pattern pattern)
        {
            switch (pattern)
            {
                case Pattern.NamedPattern named:
                    Ask(new(QueryKind.Value, JoinModuleName(named.Name.ModuleName), named.Name.Name));

                    for (var index = 0; index < named.Arguments.Count; index++)
                        VisitPattern(named.Arguments[index]);

                    break;

                case Pattern.TuplePattern tuple:
                    for (var index = 0; index < tuple.Elements.Count; index++)
                        VisitPattern(tuple.Elements[index]);

                    break;

                case Pattern.ListPattern list:
                    for (var index = 0; index < list.Elements.Count; index++)
                        VisitPattern(list.Elements[index]);

                    break;

                case Pattern.UnConsPattern cons:
                    VisitPattern(cons.Head);
                    VisitPattern(cons.Tail);
                    break;

                case Pattern.AsPattern alias:
                    VisitPattern(alias.Pattern);
                    break;

                case Pattern.AllPattern:
                case Pattern.VarPattern:
                case Pattern.UnitPattern:
                case Pattern.CharPattern:
                case Pattern.StringPattern:
                case Pattern.IntPattern:
                case Pattern.FloatPattern:
                case Pattern.RecordPattern:
                    break;

                default:
                    throw new NotImplementedException(
                        nameof(VisitPattern) + " does not handle pattern: " + pattern.GetType().Name);
            }
        }

        private void VisitFields(IReadOnlyList<RecordSetter> fields)
        {
            for (var index = 0; index < fields.Count; index++)
                VisitExpression(fields[index].Value);
        }

        private void VisitExpression(Expression expression)
        {
            switch (expression)
            {
                case Expression.Identifier identifier:
                    var name = identifier.QualifiedName;

                    if (name.Namespaces.Count > 0 || !InScope(name.DeclName))
                        Ask(new(QueryKind.Value, JoinModuleName(name.Namespaces), name.DeclName));

                    break;

                case Expression.PrefixOperator prefix:
                    Ask(new(QueryKind.Operator, "", prefix.Operator));
                    break;

                case Expression.OperatorApplication operation:
                    Ask(new(QueryKind.Operator, "", operation.Operator));
                    VisitExpression(operation.Left);
                    VisitExpression(operation.Right);
                    break;

                case Expression.Application application:
                    VisitExpression(application.Function);

                    for (var index = 0; index < application.Arguments.Count; index++)
                        VisitExpression(application.Arguments[index]);

                    break;

                case Expression.IfBlock conditional:
                    VisitExpression(conditional.Condition);
                    VisitExpression(conditional.ThenBlock);
                    VisitExpression(conditional.ElseBlock);
                    break;

                case Expression.Negation negation:
                    VisitExpression(negation.Expression);
                    break;

                case Expression.ListExpr list:
                    for (var index = 0; index < list.Elements.Count; index++)
                        VisitExpression(list.Elements[index]);

                    break;

                case Expression.TupledExpression tuple:
                    for (var index = 0; index < tuple.Elements.Count; index++)
                        VisitExpression(tuple.Elements[index]);

                    break;

                case Expression.RecordExpr record:
                    VisitFields(record.Fields);
                    break;

                case Expression.RecordAccess access:
                    VisitExpression(access.Record);
                    break;

                case Expression.RecordUpdateExpression update:
                    if (!InScope(update.RecordName))
                    {
                        Ask(new(QueryKind.Value, "", update.RecordName));
                        Ask(new(QueryKind.FreshBinding, "", update.RecordName + "__recordUpdateBase"));
                    }

                    VisitFields(update.Fields);
                    break;

                case Expression.LambdaExpression lambda:
                    {
                        var parameters = new List<string>(lambda.Arguments.Count);

                        for (var index = 0; index < lambda.Arguments.Count; index++)
                            BindPattern(lambda.Arguments[index], parameters);

                        for (var index = 0; index < lambda.Arguments.Count; index++)
                            VisitPattern(lambda.Arguments[index]);

                        if (parameters.Count > 0)
                        {
                            PushNames(parameters);
                            VisitExpression(lambda.Expression);
                            PopNames(parameters);
                        }
                        else
                        {
                            VisitExpression(lambda.Expression);
                        }

                        break;
                    }

                case Expression.CaseExpression cases:
                    VisitExpression(cases.Expression);

                    for (var index = 0; index < cases.Cases.Count; index++)
                    {
                        var branch = cases.Cases[index];
                        var bindings = new List<string>();
                        BindPattern(branch.Pattern, bindings);
                        VisitPattern(branch.Pattern);

                        if (bindings.Count > 0)
                        {
                            PushNames(bindings);
                            VisitExpression(branch.Expression);
                            PopNames(bindings);
                        }
                        else
                        {
                            VisitExpression(branch.Expression);
                        }
                    }

                    break;

                case Expression.LetExpression let:
                    {
                        var locals = new List<string>(let.Declarations.Count);

                        for (var index = 0; index < let.Declarations.Count; index++)
                        {
                            switch (let.Declarations[index])
                            {
                                case LetDeclaration.LetFunction local:
                                    Bind(local.Function.Declaration.Name, locals);
                                    break;

                                case LetDeclaration.LetDestructuring local:
                                    BindPattern(local.Pattern, locals);
                                    break;

                                default:
                                    throw new NotImplementedException(
                                        nameof(Expression) + " does not handle let: " +
                                        let.Declarations[index].GetType().Name);
                            }
                        }

                        if (locals.Count > 0)
                            PushNames(locals);

                        for (var index = 0; index < let.Declarations.Count; index++)
                        {
                            switch (let.Declarations[index])
                            {
                                case LetDeclaration.LetFunction functionDeclaration:
                                    VisitFunction(functionDeclaration.Function);
                                    break;

                                case LetDeclaration.LetDestructuring destructuring:
                                    VisitPattern(destructuring.Pattern);
                                    VisitExpression(destructuring.Expression);
                                    break;

                                default:
                                    throw new NotImplementedException(
                                        nameof(Expression) + " does not handle let: " +
                                        let.Declarations[index].GetType().Name);
                            }
                        }

                        VisitExpression(let.Expression);

                        if (locals.Count > 0)
                            PopNames(locals);

                        break;
                    }

                case Expression.UnitExpr:
                case Expression.StringLiteral:
                case Expression.CharLiteral:
                case Expression.IntegerLiteral:
                case Expression.FloatLiteral:
                case Expression.RecordAccessFunction:
                case Expression.GLSLExpression:
                    break;

                default:
                    throw new NotImplementedException(
                        nameof(Expression) + " does not handle expression: " + expression.GetType().Name);
            }
        }
    }

    private sealed class NameMapper(
        Func<DeclQualifiedName, bool, DeclQualifiedName> map,
        Func<IReadOnlyList<string>, bool>? mayRewriteNamespace = null,
        Func<string, bool>? mayRewriteOperator = null)
    {
        private Dictionary<string, int>? _scopeCounts;

        private bool InScope(string name) =>
            _scopeCounts is not null && _scopeCounts.TryGetValue(name, out var count) && count > 0;

        private void PushNames(List<string> names)
        {
            _scopeCounts ??= new Dictionary<string, int>(StringComparer.Ordinal);

            for (var index = 0; index < names.Count; index++)
            {
                var name = names[index];
                _scopeCounts[name] = _scopeCounts.GetValueOrDefault(name) + 1;
            }
        }

        private void PopNames(List<string> names)
        {
            for (var index = 0; index < names.Count; index++)
            {
                var name = names[index];
                var remaining = _scopeCounts![name] - 1;

                if (remaining is 0)
                    _scopeCounts.Remove(name);

                else
                    _scopeCounts[name] = remaining;
            }
        }

        private static void CollectPatternNames(Pattern pattern, List<string> bound)
        {
            switch (pattern)
            {
                case Pattern.VarPattern variable:
                    if (variable.Name is not "_")
                        bound.Add(variable.Name);

                    break;

                case Pattern.RecordPattern record:
                    foreach (var field in record.Fields)
                    {
                        var fieldName = field.FieldName;

                        if (fieldName is not "_")
                            bound.Add(fieldName);
                    }

                    break;

                case Pattern.TuplePattern tuple:
                    for (var index = 0; index < tuple.Elements.Count; index++)
                        CollectPatternNames(tuple.Elements[index], bound);

                    break;

                case Pattern.ListPattern list:
                    for (var index = 0; index < list.Elements.Count; index++)
                        CollectPatternNames(list.Elements[index], bound);

                    break;

                case Pattern.UnConsPattern cons:
                    CollectPatternNames(cons.Head, bound);
                    CollectPatternNames(cons.Tail, bound);
                    break;

                case Pattern.NamedPattern named:
                    for (var index = 0; index < named.Arguments.Count; index++)
                        CollectPatternNames(named.Arguments[index], bound);

                    break;

                case Pattern.AsPattern alias:
                    CollectPatternNames(alias.Pattern, bound);

                    if (alias.Name is not "_")
                        bound.Add(alias.Name);

                    break;

                case Pattern.AllPattern:
                case Pattern.UnitPattern:
                case Pattern.CharPattern:
                case Pattern.StringPattern:
                case Pattern.IntPattern:
                case Pattern.FloatPattern:
                    break;

                default:
                    throw new NotImplementedException(
                        nameof(CollectPatternNames) + " does not handle pattern: " + pattern.GetType().Name);
            }
        }

        public Declaration MapDeclaration(Declaration declaration)
        {
            switch (declaration)
            {
                case Declaration.FunctionDeclaration function:
                    var mappedFunc = MapFunction(function.Function);

                    return
                        ReferenceEquals(mappedFunc, function.Function)
                        ?
                        declaration
                        :
                        new Declaration.FunctionDeclaration(mappedFunc);

                case Declaration.AliasDeclaration alias:
                    var mappedAliasType = MapType(alias.TypeAlias.TypeAnnotation);

                    return
                        ReferenceEquals(mappedAliasType, alias.TypeAlias.TypeAnnotation)
                        ?
                        declaration
                        :
                        new Declaration.AliasDeclaration(
                            new TypeAlias(alias.TypeAlias.Name, alias.TypeAlias.Generics, mappedAliasType));

                case Declaration.ChoiceTypeDeclaration choice:
                    {
                        var constructors = choice.TypeDeclaration.Constructors;
                        ValueConstructor[]? mappedConstructors = null;

                        for (var index = 0; index < constructors.Count; index++)
                        {
                            var constructor = constructors[index];
                            var mappedArgs = MapTypeList(constructor.Arguments);

                            if (!ReferenceEquals(mappedArgs, constructor.Arguments))
                            {
                                mappedConstructors ??= CopyPrefix(constructors, index);
                                mappedConstructors[index] = ValueConstructor.Create(constructor.Name, mappedArgs);
                            }
                            else
                            {
                                mappedConstructors?[index] = constructor;
                            }
                        }

                        return
                            mappedConstructors is null
                            ?
                            declaration
                            :
                            new Declaration.ChoiceTypeDeclaration(
                                new ChoiceTypeStruct(
                                    choice.TypeDeclaration.Name,
                                    choice.TypeDeclaration.Generics,
                                    mappedConstructors));
                    }

                case Declaration.PortDeclaration port:
                    var mappedSig = MapSignature(port.Signature);

                    return
                        ReferenceEquals(mappedSig, port.Signature)
                        ?
                        declaration
                        :
                        new Declaration.PortDeclaration(mappedSig);

                case Declaration.InfixDeclaration infix:
                    var target = map(DeclQualifiedName.FromString(infix.Infix.FunctionName), false);

                    return
                        target.FullName == infix.Infix.FunctionName
                        ?
                        declaration
                        :
                        new Declaration.InfixDeclaration(infix.Infix with { FunctionName = target.FullName });

                default:
                    throw new NotImplementedException(
                        nameof(Declaration) + " does not handle declaration: " + declaration.GetType().Name);
            }
        }

        public Signature MapSignature(Signature signature)
        {
            var mappedType = MapType(signature.TypeAnnotation);

            return
                ReferenceEquals(mappedType, signature.TypeAnnotation)
                ?
                signature
                :
                signature with { TypeAnnotation = mappedType };
        }

        private FunctionStruct MapFunction(FunctionStruct function)
        {
            var arguments = function.Declaration.Arguments;
            List<string>? parameters = null;

            if (arguments.Count > 0)
            {
                parameters = new List<string>(arguments.Count);

                for (var index = 0; index < arguments.Count; index++)
                    CollectPatternNames(arguments[index], parameters);
            }

            var mappedSig = function.Signature is null ? null : MapSignature(function.Signature);
            var mappedArgs = MapPatternList(arguments);

            Expression mappedExpr;

            if (parameters is { Count: > 0 })
            {
                PushNames(parameters);
                mappedExpr = MapExpression(function.Declaration.Expression);
                PopNames(parameters);
            }
            else
            {
                mappedExpr = MapExpression(function.Declaration.Expression);
            }

            if (ReferenceEquals(mappedSig, function.Signature) &&
                ReferenceEquals(mappedArgs, arguments) &&
                ReferenceEquals(mappedExpr, function.Declaration.Expression))
            {
                return function;
            }

            return
                new FunctionStruct(
                    mappedSig,
                    new FunctionImplementation(function.Declaration.Name, mappedArgs, mappedExpr));
        }

        private IReadOnlyList<TypeAnnotation> MapTypeList(IReadOnlyList<TypeAnnotation> types)
        {
            TypeAnnotation[]? mapped = null;

            for (var index = 0; index < types.Count; index++)
            {
                var item = types[index];
                var next = MapType(item);

                if (!ReferenceEquals(next, item))
                {
                    mapped ??= CopyPrefix(types, index);
                    mapped[index] = next;
                }
                else
                {
                    mapped?[index] = item;
                }
            }

            return mapped ?? types;
        }

        private TypeAnnotation MapType(TypeAnnotation type)
        {
            switch (type)
            {
                case TypeAnnotation.Typed typed:
                    var mappedArgs = MapTypeList(typed.TypeArguments);

                    if (mayRewriteNamespace is not null && !mayRewriteNamespace(typed.ModuleName))
                    {
                        return
                            ReferenceEquals(mappedArgs, typed.TypeArguments)
                            ?
                            type
                            :
                            new TypeAnnotation.Typed(typed.ModuleName, typed.Name, mappedArgs);
                    }

                    var originalName = DeclQualifiedName.Create(typed.ModuleName, typed.Name);
                    var mappedName = map(originalName, true);

                    if (ReferenceEquals(mappedName, originalName) && ReferenceEquals(mappedArgs, typed.TypeArguments))
                        return type;

                    return new TypeAnnotation.Typed(mappedName.Namespaces, mappedName.DeclName, mappedArgs);

                case TypeAnnotation.Tupled tuple:
                    var mappedTuple = MapTypeList(tuple.TypeAnnotations);

                    return
                        ReferenceEquals(mappedTuple, tuple.TypeAnnotations)
                        ?
                        type
                        :
                        new TypeAnnotation.Tupled(mappedTuple);

                case TypeAnnotation.FunctionTypeAnnotation function:
                    var mappedArg = MapType(function.ArgumentType);
                    var mappedRet = MapType(function.ReturnType);

                    return
                        ReferenceEquals(mappedArg, function.ArgumentType) &&
                        ReferenceEquals(mappedRet, function.ReturnType)
                        ?
                        type
                        :
                        new TypeAnnotation.FunctionTypeAnnotation(mappedArg, mappedRet);

                case TypeAnnotation.Record record:
                    var mappedRec = MapRecordType(record.RecordDefinition);

                    return
                        ReferenceEquals(mappedRec, record.RecordDefinition)
                        ?
                        type
                        :
                        new TypeAnnotation.Record(mappedRec);

                case TypeAnnotation.GenericRecord record:
                    var mappedGenRec = MapRecordType(record.RecordDefinition);

                    return
                        ReferenceEquals(mappedGenRec, record.RecordDefinition)
                        ?
                        type
                        :
                        new TypeAnnotation.GenericRecord(record.GenericName, mappedGenRec);

                case TypeAnnotation.GenericType:
                case TypeAnnotation.Unit:
                    return type;

                default:
                    throw new NotImplementedException(
                        nameof(MapType) + " does not handle type: " + type.GetType().Name);
            }
        }

        private RecordDefinition MapRecordType(RecordDefinition record)
        {
            RecordField[]? mapped = null;

            for (var index = 0; index < record.Fields.Count; index++)
            {
                var field = record.Fields[index];
                var nextType = MapType(field.FieldType);

                if (!ReferenceEquals(nextType, field.FieldType))
                {
                    mapped ??= CopyPrefix(record.Fields, index);
                    mapped[index] = RecordField.Create(field.FieldName, nextType);
                }
                else
                {
                    mapped?[index] = field;
                }
            }

            return mapped is null ? record : new RecordDefinition(mapped);
        }

        private IReadOnlyList<Pattern> MapPatternList(IReadOnlyList<Pattern> patterns)
        {
            Pattern[]? mapped = null;

            for (var index = 0; index < patterns.Count; index++)
            {
                var item = patterns[index];
                var next = MapPattern(item);

                if (!ReferenceEquals(next, item))
                {
                    mapped ??= CopyPrefix(patterns, index);
                    mapped[index] = next;
                }
                else
                {
                    mapped?[index] = item;
                }
            }

            return mapped ?? patterns;
        }

        public Pattern MapPattern(Pattern pattern)
        {
            switch (pattern)
            {
                case Pattern.NamedPattern named:
                    var mappedArgs = MapPatternList(named.Arguments);

                    if (mayRewriteNamespace is not null && !mayRewriteNamespace(named.Name.ModuleName))
                    {
                        return
                            ReferenceEquals(mappedArgs, named.Arguments)
                            ?
                            pattern
                            :
                            new Pattern.NamedPattern(named.Name, mappedArgs);
                    }

                    var originalName = DeclQualifiedName.Create(named.Name.ModuleName, named.Name.Name);
                    var mappedName = map(originalName, false);

                    if (ReferenceEquals(mappedName, originalName) && ReferenceEquals(mappedArgs, named.Arguments))
                        return pattern;

                    return
                        new Pattern.NamedPattern(
                            new QualifiedNameRef(mappedName.Namespaces, mappedName.DeclName),
                            mappedArgs);

                case Pattern.TuplePattern tuple:
                    var mappedTuple = MapPatternList(tuple.Elements);

                    return
                        ReferenceEquals(mappedTuple, tuple.Elements) ? pattern : new Pattern.TuplePattern(mappedTuple);

                case Pattern.ListPattern list:
                    var mappedList = MapPatternList(list.Elements);
                    return ReferenceEquals(mappedList, list.Elements) ? pattern : new Pattern.ListPattern(mappedList);

                case Pattern.UnConsPattern cons:
                    var mappedHead = MapPattern(cons.Head);
                    var mappedTail = MapPattern(cons.Tail);

                    return
                        ReferenceEquals(mappedHead, cons.Head) && ReferenceEquals(mappedTail, cons.Tail)
                        ?
                        pattern
                        :
                        new Pattern.UnConsPattern(mappedHead, mappedTail);

                case Pattern.AsPattern alias:
                    var mappedInner = MapPattern(alias.Pattern);

                    return
                        ReferenceEquals(mappedInner, alias.Pattern)
                        ?
                        pattern
                        :
                        new Pattern.AsPattern(mappedInner, alias.Name);

                case Pattern.AllPattern:
                case Pattern.VarPattern:
                case Pattern.UnitPattern:
                case Pattern.CharPattern:
                case Pattern.StringPattern:
                case Pattern.IntPattern:
                case Pattern.FloatPattern:
                case Pattern.RecordPattern:
                    return pattern;

                default:
                    throw new NotImplementedException(
                        nameof(MapPattern) + " does not handle pattern: " + pattern.GetType().Name);
            }
        }

        private IReadOnlyList<RecordSetter> MapFields(IReadOnlyList<RecordSetter> fields)
        {
            RecordSetter[]? mapped = null;

            for (var index = 0; index < fields.Count; index++)
            {
                var field = fields[index];
                var nextValue = MapExpression(field.Value);

                if (!ReferenceEquals(nextValue, field.Value))
                {
                    mapped ??= CopyPrefix(fields, index);
                    mapped[index] = field with { Value = nextValue };
                }
                else
                {
                    mapped?[index] = field;
                }
            }

            return mapped ?? fields;
        }

        private IReadOnlyList<Expression> MapExpressionList(IReadOnlyList<Expression> expressions)
        {
            Expression[]? mapped = null;

            for (var index = 0; index < expressions.Count; index++)
            {
                var item = expressions[index];
                var next = MapExpression(item);

                if (!ReferenceEquals(next, item))
                {
                    mapped ??= CopyPrefix(expressions, index);
                    mapped[index] = next;
                }
                else
                {
                    mapped?[index] = item;
                }
            }

            return mapped ?? expressions;
        }

        private Expression MapExpression(Expression expression)
        {
            switch (expression)
            {
                case Expression.Identifier identifier:
                    var name = identifier.QualifiedName;

                    if (name.Namespaces.Count is 0 && InScope(name.DeclName))
                        return expression;

                    if (mayRewriteNamespace is not null && !mayRewriteNamespace(name.Namespaces))
                        return expression;

                    var mappedName = map(name, false);
                    return ReferenceEquals(mappedName, name) ? expression : new Expression.Identifier(mappedName);

                case Expression.PrefixOperator:
                    return expression;

                case Expression.OperatorApplication operation:
                    var mappedLeft = MapExpression(operation.Left);
                    var mappedRight = MapExpression(operation.Right);

                    if (mayRewriteOperator is not null && !mayRewriteOperator(operation.Operator))
                    {
                        return
                            ReferenceEquals(mappedLeft, operation.Left) &&
                            ReferenceEquals(mappedRight, operation.Right)
                            ?
                            expression
                            :
                            new Expression.OperatorApplication(
                                operation.Operator,
                                operation.Direction,
                                mappedLeft,
                                mappedRight);
                    }

                    var opOriginal = DeclQualifiedName.FromString(operation.Operator);
                    var opMapped = map(opOriginal, false);

                    if (opMapped.FullName == operation.Operator &&
                        ReferenceEquals(mappedLeft, operation.Left) &&
                        ReferenceEquals(mappedRight, operation.Right))
                    {
                        return expression;
                    }

                    return
                        new Expression.OperatorApplication(
                            opMapped.FullName,
                            operation.Direction,
                            mappedLeft,
                            mappedRight);

                case Expression.Application application:
                    var mappedFn = MapExpression(application.Function);
                    var mappedArgs = MapExpressionList(application.Arguments);

                    return
                        ReferenceEquals(mappedFn, application.Function) &&
                        ReferenceEquals(mappedArgs, application.Arguments)
                        ?
                        expression
                        :
                        new Expression.Application(mappedFn, mappedArgs);

                case Expression.IfBlock conditional:
                    var mappedCond = MapExpression(conditional.Condition);
                    var mappedThen = MapExpression(conditional.ThenBlock);
                    var mappedElse = MapExpression(conditional.ElseBlock);

                    return
                        ReferenceEquals(mappedCond, conditional.Condition) &&
                        ReferenceEquals(mappedThen, conditional.ThenBlock) &&
                        ReferenceEquals(mappedElse, conditional.ElseBlock)
                        ?
                        expression
                        :
                        new Expression.IfBlock(mappedCond, mappedThen, mappedElse);

                case Expression.Negation negation:
                    var mappedNeg = MapExpression(negation.Expression);

                    return
                        ReferenceEquals(mappedNeg, negation.Expression)
                        ?
                        expression
                        :
                        new Expression.Negation(mappedNeg);

                case Expression.ListExpr list:
                    var mappedElements = MapExpressionList(list.Elements);

                    return
                        ReferenceEquals(mappedElements, list.Elements)
                        ?
                        expression
                        :
                        new Expression.ListExpr(mappedElements);

                case Expression.TupledExpression tuple:
                    var mappedTuple = MapExpressionList(tuple.Elements);

                    return
                        ReferenceEquals(mappedTuple, tuple.Elements)
                        ?
                        expression
                        :
                        new Expression.TupledExpression(mappedTuple);

                case Expression.RecordExpr record:
                    var mappedFields = MapFields(record.Fields);

                    return
                        ReferenceEquals(mappedFields, record.Fields)
                        ?
                        expression
                        :
                        new Expression.RecordExpr(mappedFields);

                case Expression.RecordAccess access:
                    var mappedRec = MapExpression(access.Record);
                    return ReferenceEquals(mappedRec, access.Record) ? expression : access with { Record = mappedRec };

                case Expression.RecordUpdateExpression update:
                    var mappedUpdateFields = MapFields(update.Fields);

                    return
                        ReferenceEquals(mappedUpdateFields, update.Fields)
                        ?
                        expression
                        :
                        new Expression.RecordUpdateExpression(update.RecordName, mappedUpdateFields);

                case Expression.LambdaExpression lambda:
                    {
                        var parameters = new List<string>(lambda.Arguments.Count);

                        for (var index = 0; index < lambda.Arguments.Count; index++)
                            CollectPatternNames(lambda.Arguments[index], parameters);

                        var mappedLambdaArgs = MapPatternList(lambda.Arguments);
                        Expression mappedBody;

                        if (parameters.Count > 0)
                        {
                            PushNames(parameters);
                            mappedBody = MapExpression(lambda.Expression);
                            PopNames(parameters);
                        }
                        else
                        {
                            mappedBody = MapExpression(lambda.Expression);
                        }

                        return
                            ReferenceEquals(mappedLambdaArgs, lambda.Arguments) &&
                            ReferenceEquals(mappedBody, lambda.Expression)
                            ?
                            expression
                            :
                            new Expression.LambdaExpression(mappedLambdaArgs, mappedBody);
                    }

                case Expression.CaseExpression cases:
                    {
                        var mappedScrutinee = MapExpression(cases.Expression);
                        Case[]? mappedBranches = null;

                        for (var index = 0; index < cases.Cases.Count; index++)
                        {
                            var branch = cases.Cases[index];
                            var bindings = new List<string>();
                            CollectPatternNames(branch.Pattern, bindings);
                            var mappedPat = MapPattern(branch.Pattern);
                            Expression mappedBranchExpr;

                            if (bindings.Count > 0)
                            {
                                PushNames(bindings);
                                mappedBranchExpr = MapExpression(branch.Expression);
                                PopNames(bindings);
                            }
                            else
                            {
                                mappedBranchExpr = MapExpression(branch.Expression);
                            }

                            if (!ReferenceEquals(mappedPat, branch.Pattern) ||
                                !ReferenceEquals(mappedBranchExpr, branch.Expression))
                            {
                                mappedBranches ??= CopyPrefix(cases.Cases, index);
                                mappedBranches[index] = new Case(mappedPat, mappedBranchExpr);
                            }
                            else
                            {
                                mappedBranches?[index] = branch;
                            }
                        }

                        return
                            ReferenceEquals(mappedScrutinee, cases.Expression) && mappedBranches is null
                            ?
                            expression
                            :
                            new Expression.CaseExpression(mappedScrutinee, mappedBranches ?? cases.Cases);
                    }

                case Expression.LetExpression let:
                    {
                        var locals = new List<string>(let.Declarations.Count);

                        for (var index = 0; index < let.Declarations.Count; index++)
                        {
                            switch (let.Declarations[index])
                            {
                                case LetDeclaration.LetFunction local:
                                    if (local.Function.Declaration.Name is not "_")
                                        locals.Add(local.Function.Declaration.Name);

                                    break;

                                case LetDeclaration.LetDestructuring local:
                                    CollectPatternNames(local.Pattern, locals);
                                    break;

                                default:
                                    throw new NotImplementedException(
                                        nameof(Expression) + " does not handle let: " +
                                        let.Declarations[index].GetType().Name);
                            }
                        }

                        if (locals.Count > 0)
                            PushNames(locals);

                        LetDeclaration[]? mappedDecls = null;

                        for (var index = 0; index < let.Declarations.Count; index++)
                        {
                            var local = let.Declarations[index];

                            var nextLocal =
                                local switch
                                {
                                    LetDeclaration.LetFunction fn =>
                                    MapFunction(fn.Function) is var mfn && ReferenceEquals(mfn, fn.Function)
                                    ?
                                    local
                                    :
                                    new LetDeclaration.LetFunction(mfn),

                                    LetDeclaration.LetDestructuring ds =>
                                    (MapPattern(ds.Pattern), MapExpression(ds.Expression)) is var (mp, me) &&
                                    ReferenceEquals(mp, ds.Pattern) && ReferenceEquals(me, ds.Expression)
                                    ?
                                    local
                                    :
                                    new LetDeclaration.LetDestructuring(mp, me),

                                    _ =>
                                    throw new NotImplementedException(
                                        nameof(Expression) + " does not handle let: " + local.GetType().Name)
                                };

                            if (!ReferenceEquals(nextLocal, local))
                            {
                                mappedDecls ??= CopyPrefix(let.Declarations, index);
                                mappedDecls[index] = nextLocal;
                            }
                            else
                            {
                                mappedDecls?[index] = local;
                            }
                        }

                        var mappedBody = MapExpression(let.Expression);

                        if (locals.Count > 0)
                            PopNames(locals);

                        return
                            mappedDecls is null && ReferenceEquals(mappedBody, let.Expression)
                            ?
                            expression
                            :
                            new Expression.LetExpression(mappedDecls ?? let.Declarations, mappedBody);
                    }

                case Expression.UnitExpr:
                case Expression.StringLiteral:
                case Expression.CharLiteral:
                case Expression.IntegerLiteral:
                case Expression.FloatLiteral:
                case Expression.RecordAccessFunction:
                case Expression.GLSLExpression:
                    return expression;

                default:
                    throw new NotImplementedException(
                        nameof(Expression) + " does not handle expression: " + expression.GetType().Name);
            }
        }

        private static T[] CopyPrefix<T>(IReadOnlyList<T> source, int count)
        {
            var copy = new T[source.Count];

            for (var index = 0; index < count; index++)
                copy[index] = source[index];

            return copy;
        }
    }

    private sealed class Worker(IEnumerable<ResolutionAnswer> answers, bool preserveOperators)
    {
        private readonly Dictionary<NameQuery, ResolutionAnswer> _answers = answers.ToDictionary(item => item.Query);

        public List<ReferenceUse> References { get; } = [];

        public List<SyntaxDiagnostic> Diagnostics { get; } = [];

        public List<PathProjection> Projections { get; } = [];

        private void Project(DeclarationPath input, DeclarationPath output) => Projections.Add(new(output, input));

        private ResolutionAnswer Ask(NameQuery query) =>
            _answers.TryGetValue(query, out var answer)
            ?
            answer
            :
            throw new InvalidOperationException("Missing explicit resolution answer for " + query);

        private DeclQualifiedName Resolve(NameQuery query, DeclarationPath path)
        {
            var answer = Ask(query);

            switch (answer.Kind)
            {
                case ResolutionKind.Declaration:
                case ResolutionKind.TypeOnly:
                case ResolutionKind.DeferredQualified:
                    References.Add(
                        new(
                            answer.Slot,
                            answer.Symbol,
                            query.Kind is QueryKind.Type,
                            answer.Kind is ResolutionKind.TypeOnly,
                            path));

                    return SlotName(answer.Slot, answer.Symbol);

                case ResolutionKind.Native:
                    return DeclQualifiedName.FromString(answer.NativeModule + "." + answer.Symbol);

                case ResolutionKind.MissingName:
                case ResolutionKind.MissingModule:
                case ResolutionKind.Private:
                case ResolutionKind.WrongNamespace:
                case ResolutionKind.UnimportedQualifier:
                case ResolutionKind.Ambiguous:
                    Diagnostics.Add(new(path, query, answer.Kind));

                    return
                        DeclQualifiedName.FromString(
                            (query.Qualifier.Length is 0 ? "" : query.Qualifier + ".") + query.Name);

                case ResolutionKind.Present:
                case ResolutionKind.Absent:
                    throw new InvalidOperationException("A binding-presence answer cannot resolve a reference.");

                default:
                    throw new NotImplementedException(nameof(Resolve) + " does not handle resolution: " + answer.Kind);
            }
        }

        private void Bind(string name, DeclarationPath path, HashSet<string> bound, ImmutableHashSet<string> outer)
        {
            if (name is "_")
                return;

            var query = new NameQuery(QueryKind.ModuleBinding, "", name);
            var present = Ask(query).Kind is ResolutionKind.Present;

            if (!bound.Add(name) || outer.Contains(name) || present)
                Diagnostics.Add(new(path, query, ResolutionKind.Present));
        }

        private void BindPattern(
            Pattern pattern,
            Func<PatternPath, DeclarationPath> path,
            HashSet<string> bound,
            ImmutableHashSet<string> outer)
        {
            switch (pattern)
            {
                case Pattern.VarPattern variable:
                    Bind(variable.Name, path(PatternPath.Whole), bound, outer);
                    break;

                case Pattern.RecordPattern record:
                    foreach (var (field, index) in record.Fields.Select((field, index) => (field, index)))
                    {
                        Bind(field.FieldName, path(new PatternPath.RecordPatternField(index)), bound, outer);
                    }

                    break;

                case Pattern.TuplePattern tuple:
                    for (var index = 0; index < tuple.Elements.Count; index++)
                    {
                        BindPattern(
                            tuple.Elements[index],
                            path.Below((PatternPath child) => new PatternPath.TuplePatternElement(index, child)),
                            bound,
                            outer);
                    }

                    break;

                case Pattern.ListPattern list:
                    for (var index = 0; index < list.Elements.Count; index++)
                    {
                        BindPattern(
                            list.Elements[index],
                            path.Below((PatternPath child) => new PatternPath.ListPatternElement(index, child)),
                            bound,
                            outer);
                    }

                    break;

                case Pattern.UnConsPattern cons:
                    BindPattern(
                        cons.Head,
                        path.Below(static (PatternPath child) => new PatternPath.ConsHead(child)),
                        bound,
                        outer);

                    BindPattern(
                        cons.Tail,
                        path.Below(static (PatternPath child) => new PatternPath.ConsTail(child)),
                        bound,
                        outer);

                    break;

                case Pattern.NamedPattern named:
                    for (var index = 0; index < named.Arguments.Count; index++)
                    {
                        BindPattern(
                            named.Arguments[index],
                            path.Below((PatternPath child) => new PatternPath.PatternArgument(index, child)),
                            bound,
                            outer);
                    }

                    break;

                case Pattern.AsPattern alias:
                    BindPattern(
                        alias.Pattern,
                        path.Below(static (PatternPath child) => new PatternPath.AliasedPattern(child)),
                        bound,
                        outer);

                    Bind(alias.Name, path(PatternPath.Whole), bound, outer);
                    break;

                case Pattern.AllPattern:
                case Pattern.UnitPattern:
                case Pattern.CharPattern:
                case Pattern.StringPattern:
                case Pattern.IntPattern:
                case Pattern.FloatPattern:
                    break;

                default:
                    throw new NotImplementedException(
                        nameof(BindPattern) + " does not handle pattern: " + pattern.GetType().Name);
            }
        }

        public Declaration RewriteDeclaration(Declaration declaration)
        {
            Project(DeclarationPath.Whole, DeclarationPath.Whole);

            switch (declaration)
            {
                case Declaration.FunctionDeclaration function:
                    return
                        new Declaration.FunctionDeclaration(
                            Function(
                                function.Function,
                                static child => new DeclarationPath.InFunction(new FunctionPath.InSignature(child)),
                                static child => new DeclarationPath.InFunction(new FunctionPath.InSignature(child)),
                                static child => new DeclarationPath.InFunction(new FunctionPath.InImplementation(child)),
                                static child => new DeclarationPath.InFunction(new FunctionPath.InImplementation(child)),
                                []));

                case Declaration.AliasDeclaration alias:
                    return
                        new Declaration.AliasDeclaration(
                            new TypeAlias(
                                alias.TypeAlias.Name,
                                alias.TypeAlias.Generics,
                                Type(
                                    alias.TypeAlias.TypeAnnotation,
                                    static child => new DeclarationPath.InAliasAnnotation(child),
                                    static child => new DeclarationPath.InAliasAnnotation(child))
                                ));

                case Declaration.ChoiceTypeDeclaration choice:
                    return
                        new Declaration.ChoiceTypeDeclaration(
                            new ChoiceTypeStruct(
                                choice.TypeDeclaration.Name,
                                choice.TypeDeclaration.Generics,
                                [
                                    .. choice.TypeDeclaration.Constructors.Select(
                                        (constructor, index) =>
                                        {
                                            Func<ConstructorPath, DeclarationPath> constructorPath =
                                                child => new DeclarationPath.InChoiceConstructor(index, child);

                                            var whole = constructorPath(ConstructorPath.Whole);
                                            Project(whole, whole);

                                            return
                                                ValueConstructor.Create(
                                                    constructor.Name,
                                                    [
                                                        .. constructor.Arguments
                                                        .Select(
                                                            (argument, argumentIndex) =>
                                                            {
                                                                var path =
                                                                    constructorPath.Below(
                                                                        (TypePath child) =>
                                                                        new ConstructorPath.ConstructorArgument(
                                                                            argumentIndex,
                                                                            child));

                                                                return Type(argument, path, path);
                                                            })
                                                    ]);
                                        })
                                ]));

                case Declaration.PortDeclaration port:
                    return
                        new Declaration.PortDeclaration(
                            Signature(
                                port.Signature,
                                static child => new DeclarationPath.InPortSignature(child),
                                static child => new DeclarationPath.InPortSignature(child)));

                case Declaration.InfixDeclaration infix:
                    var target = Resolve(new(QueryKind.Value, "", infix.Infix.FunctionName), DeclarationPath.Whole);
                    return new Declaration.InfixDeclaration(infix.Infix with { FunctionName = target.FullName });

                default:
                    throw new NotImplementedException(
                        nameof(Declaration) + " does not handle declaration: " + declaration.GetType().Name);
            }
        }

        private Signature Signature(
            Signature signature,
            Func<SignaturePath, DeclarationPath> input,
            Func<SignaturePath, DeclarationPath> output)
        {
            Project(input(SignaturePath.Whole), output(SignaturePath.Whole));

            return
                signature with
                {
                    TypeAnnotation =
                    Type(
                        signature.TypeAnnotation,
                        input.Below(static (TypePath child) => new SignaturePath.SignatureAnnotation(child)),
                        output.Below(static (TypePath child) => new SignaturePath.SignatureAnnotation(child)))
                };
        }

        private FunctionStruct Function(
            FunctionStruct function,
            Func<SignaturePath, DeclarationPath> inputSignature,
            Func<SignaturePath, DeclarationPath> outputSignature,
            Func<ImplementationPath, DeclarationPath> from,
            Func<ImplementationPath, DeclarationPath> to,
            ImmutableHashSet<string> scope)
        {
            Project(from(ImplementationPath.Whole), to(ImplementationPath.Whole));
            var parameters = new HashSet<string>();

            for (var index = 0; index < function.Declaration.Arguments.Count; index++)
            {
                BindPattern(
                    function.Declaration.Arguments[index],
                    from.Below((PatternPath child) => new ImplementationPath.Parameter(index, child)),
                    parameters,
                    []);
            }

            return
                new(
                    function.Signature is null
                    ?
                    null
                    :
                    Signature(
                        function.Signature,
                        inputSignature,
                        outputSignature),
                    new FunctionImplementation(
                        function.Declaration.Name,
                        [
                            .. function.Declaration.Arguments.Select(
                                (pattern, index) =>
                                RewritePattern(
                                    pattern,
                                    from.Below((PatternPath child) => new ImplementationPath.Parameter(index, child)),
                                    to.Below((PatternPath child) => new ImplementationPath.Parameter(index, child))))
                        ],
                        RewriteExpression(
                            function.Declaration.Expression,
                            from.Below(static (ExpressionPath child) => new ImplementationPath.FunctionBody(child)),
                            to.Below(static (ExpressionPath child) => new ImplementationPath.FunctionBody(child)),
                            scope.Union(parameters))
                        ));
        }

        private TypeAnnotation Type(
            TypeAnnotation type,
            Func<TypePath, DeclarationPath> input,
            Func<TypePath, DeclarationPath> output)
        {
            var whole = input(TypePath.Whole);
            Project(whole, output(TypePath.Whole));

            switch (type)
            {
                case TypeAnnotation.Typed typed:
                    var name = Resolve(new(QueryKind.Type, string.Join(".", typed.ModuleName), typed.Name), whole);

                    return
                        new TypeAnnotation.Typed(
                            name.Namespaces,
                            name.DeclName,
                            [
                                .. typed.TypeArguments.Select(
                                    (argument, index) => Type(
                                        argument,
                                        input.Below((TypePath child) => new TypePath.TypeArgument(index, child)),
                                        output.Below((TypePath child) => new TypePath.TypeArgument(index, child))))
                            ]);

                case TypeAnnotation.Tupled tuple:
                    return
                        new TypeAnnotation.Tupled(
                            [
                                .. tuple.TypeAnnotations.Select(
                                    (child, index) => Type(
                                        child,
                                        input.Below((TypePath path) => new TypePath.TupleTypeElement(index, path)),
                                        output.Below((TypePath path) => new TypePath.TupleTypeElement(index, path))))
                            ]);

                case TypeAnnotation.FunctionTypeAnnotation function:
                    return
                        new TypeAnnotation.FunctionTypeAnnotation(
                            Type(
                                function.ArgumentType,
                                input.Below(static (TypePath child) => new TypePath.ArrowInput(child)),
                                output.Below(static (TypePath child) => new TypePath.ArrowInput(child))),
                            Type(
                                function.ReturnType,
                                input.Below(static (TypePath child) => new TypePath.ArrowOutput(child)),
                                output.Below(static (TypePath child) => new TypePath.ArrowOutput(child))));

                case TypeAnnotation.Record record:
                    return
                        new TypeAnnotation.Record(
                            RecordType(record.RecordDefinition, input, output, extensible: false));

                case TypeAnnotation.GenericRecord record:
                    return
                        new TypeAnnotation.GenericRecord(
                            record.GenericName,
                            RecordType(record.RecordDefinition, input, output, extensible: true));

                case TypeAnnotation.GenericType:
                case TypeAnnotation.Unit:
                    return type;

                default:
                    throw new NotImplementedException(nameof(Type) + " does not handle type: " + type.GetType().Name);
            }
        }

        private RecordDefinition RecordType(
            RecordDefinition record,
            Func<TypePath, DeclarationPath> input,
            Func<TypePath, DeclarationPath> output,
            bool extensible)
        {
            var occurrences = new Dictionary<string, int>();

            return
                new(
                    [
                        .. record.Fields.Select(
                            field =>
                            {
                                var occurrence = occurrences.GetValueOrDefault(field.FieldName);
                                occurrences[field.FieldName] = occurrence + 1;

                                Func<FieldPath, TypePath> edge =
                                    child =>
                                    extensible
                                    ?
                                    new TypePath.ExtensibleRecordField(field.FieldName, occurrence, child)
                                    :
                                    new TypePath.RecordField(field.FieldName, occurrence, child);

                                var from = input.Below(edge);
                                var to = output.Below(edge);
                                Project(from(FieldPath.Whole), to(FieldPath.Whole));

                                return
                                    RecordField.Create(
                                        field.FieldName,
                                        Type(
                                            field.FieldType,
                                            from.Below(static (TypePath child) => new FieldPath.FieldType(child)),
                                            to.Below(static (TypePath child) => new FieldPath.FieldType(child))));
                            })
                    ]);
        }

        private Pattern RewritePattern(
            Pattern pattern,
            Func<PatternPath, DeclarationPath> input,
            Func<PatternPath, DeclarationPath> output)
        {
            var whole = input(PatternPath.Whole);
            Project(whole, output(PatternPath.Whole));

            switch (pattern)
            {
                case Pattern.NamedPattern named:
                    var name =
                        Resolve(new(QueryKind.Value, string.Join(".", named.Name.ModuleName), named.Name.Name), whole);

                    return
                        new Pattern.NamedPattern(
                            new QualifiedNameRef(name.Namespaces, name.DeclName),
                            [
                                .. named.Arguments.Select(
                                    (argument, index) => RewritePattern(
                                        argument,
                                        input.Below(
                                            (PatternPath child) => new PatternPath.PatternArgument(index, child)),
                                        output.Below(
                                            (PatternPath child) => new PatternPath.PatternArgument(index, child))))
                            ]);

                case Pattern.TuplePattern tuple:
                    return
                        new Pattern.TuplePattern(
                            [
                                .. tuple.Elements.Select(
                                    (child, index) => RewritePattern(
                                        child,
                                        input.Below(
                                            (PatternPath path) => new PatternPath.TuplePatternElement(index, path)),
                                        output.Below(
                                            (PatternPath path) => new PatternPath.TuplePatternElement(index, path))))
                            ]);

                case Pattern.ListPattern list:
                    return
                        new Pattern.ListPattern(
                            [
                                .. list.Elements.Select(
                                    (child, index) => RewritePattern(
                                        child,
                                        input.Below(
                                            (PatternPath path) => new PatternPath.ListPatternElement(index, path)),
                                        output.Below(
                                            (PatternPath path) => new PatternPath.ListPatternElement(index, path))))
                            ]);

                case Pattern.UnConsPattern cons:
                    return
                        new Pattern.UnConsPattern(
                            RewritePattern(
                                cons.Head,
                                input.Below(static (PatternPath child) => new PatternPath.ConsHead(child)),
                                output.Below(static (PatternPath child) => new PatternPath.ConsHead(child))),
                            RewritePattern(
                                cons.Tail,
                                input.Below(static (PatternPath child) => new PatternPath.ConsTail(child)),
                                output.Below(static (PatternPath child) => new PatternPath.ConsTail(child))));

                case Pattern.AsPattern alias:
                    return
                        new Pattern.AsPattern(
                            RewritePattern(
                                alias.Pattern,
                                input.Below(static (PatternPath child) => new PatternPath.AliasedPattern(child)),
                                output.Below(static (PatternPath child) => new PatternPath.AliasedPattern(child))),
                            alias.Name);

                case Pattern.AllPattern:
                case Pattern.VarPattern:
                case Pattern.UnitPattern:
                case Pattern.CharPattern:
                case Pattern.StringPattern:
                case Pattern.IntPattern:
                case Pattern.FloatPattern:
                case Pattern.RecordPattern:
                    return pattern;

                default:
                    throw new NotImplementedException(
                        nameof(Pattern) + " does not handle pattern: " + pattern.GetType().Name);
            }
        }

        private IReadOnlyList<RecordSetter> Fields(
            IReadOnlyList<RecordSetter> fields,
            Func<ExpressionPath, DeclarationPath> input,
            Func<ExpressionPath, DeclarationPath> output,
            ImmutableHashSet<string> scope,
            bool update)
        {
            var occurrences = new Dictionary<string, int>();

            return
                [
                .. fields.Select(
                    field =>
                    {
                        var occurrence = occurrences.GetValueOrDefault(field.FieldName);
                        occurrences[field.FieldName] = occurrence + 1;

                        Func<SetterPath, ExpressionPath> edge =
                            child =>
                            update
                            ?
                            new ExpressionPath.UpdatedField(field.FieldName, occurrence, child)
                            :
                            new ExpressionPath.RecordSetter(field.FieldName, occurrence, child);

                        var from = input.Below(edge);
                        var to = output.Below(edge);
                        Project(from(SetterPath.Whole), to(SetterPath.Whole));

                        return
                            field with
                            {
                                Value =
                                RewriteExpression(
                                    field.Value,
                                    from.Below(static (ExpressionPath child) => new SetterPath.SetterValue(child)),
                                    to.Below(static (ExpressionPath child) => new SetterPath.SetterValue(child)),
                                    scope)
                            };
                    })
                ];
        }

        private Expression RewriteExpression(
            Expression expression,
            Func<ExpressionPath, DeclarationPath> input,
            Func<ExpressionPath, DeclarationPath> output,
            ImmutableHashSet<string> scope)
        {
            var whole = input(ExpressionPath.Whole);
            Project(whole, output(ExpressionPath.Whole));

            Expression Child(Expression child, Func<ExpressionPath, ExpressionPath> edge) =>
                RewriteExpression(
                    child,
                    input.Below(edge),
                    output.Below(edge),
                    scope);

            switch (expression)
            {
                case Expression.Identifier identifier:
                    var name = identifier.QualifiedName;

                    return
                        name.Namespaces.Count is 0 && scope.Contains(name.DeclName)
                        ?
                        expression
                        :
                        new Expression.Identifier(
                            Resolve(new(QueryKind.Value, string.Join(".", name.Namespaces), name.DeclName), whole));

                case Expression.PrefixOperator prefix:
                    return new Expression.Identifier(Resolve(new(QueryKind.Operator, "", prefix.Operator), whole));

                case Expression.OperatorApplication operation:
                    var function = Resolve(new(QueryKind.Operator, "", operation.Operator), whole);

                    if (preserveOperators)
                    {
                        return
                            new Expression.OperatorApplication(
                                function.FullName,
                                operation.Direction,
                                Child(operation.Left, static child => new ExpressionPath.OperatorLeft(child)),
                                Child(operation.Right, static child => new ExpressionPath.OperatorRight(child)));
                    }

                    Project(whole, output(new ExpressionPath.ApplicationFunction(ExpressionPath.Whole)));

                    return
                        new Expression.Application(
                            new Expression.Identifier(function),
                            [
                            RewriteExpression(
                                operation.Left,
                                input.Below(static (ExpressionPath child) => new ExpressionPath.OperatorLeft(child)),
                                output.Below(
                                    static (ExpressionPath child) => new ExpressionPath.ApplicationArgument(0, child)),
                                scope),
                            RewriteExpression(
                                operation.Right,
                                input.Below(static (ExpressionPath child) => new ExpressionPath.OperatorRight(child)),
                                output.Below(
                                    static (ExpressionPath child) => new ExpressionPath.ApplicationArgument(1, child)),
                                scope)
                            ]);

                case Expression.Application application:
                    return
                        new Expression.Application(
                            Child(application.Function, static child => new ExpressionPath.ApplicationFunction(child)),
                            [
                                .. application.Arguments.Select(
                                    (argument, index) => Child(argument, child => new ExpressionPath.ApplicationArgument(index, child)))
                            ]);

                case Expression.IfBlock conditional:
                    return
                        new Expression.IfBlock(
                            Child(conditional.Condition, static child => new ExpressionPath.IfCondition(child)),
                            Child(conditional.ThenBlock, static child => new ExpressionPath.IfThen(child)),
                            Child(conditional.ElseBlock, static child => new ExpressionPath.IfElse(child)));

                case Expression.Negation negation:
                    return
                        new Expression.Negation(
                            Child(negation.Expression, static child => new ExpressionPath.Negated(child)));

                case Expression.ListExpr list:
                    return
                        new Expression.ListExpr(
                            [
                            .. list.Elements.Select(
                                (element, index) => Child(element, child => new ExpressionPath.ListElement(index, child)))
                            ]);

                case Expression.TupledExpression tuple:
                    return
                        new Expression.TupledExpression(
                            [
                            .. tuple.Elements.Select(
                                (element, index) => Child(element, child => new ExpressionPath.TupleElement(index, child)))
                            ]);

                case Expression.RecordExpr record:
                    return new Expression.RecordExpr(Fields(record.Fields, input, output, scope, update: false));

                case Expression.RecordAccess access:
                    return
                        access with
                        {
                            Record =
                            Child(access.Record, static child => new ExpressionPath.AccessedRecord(child))
                        };

                case Expression.RecordUpdateExpression update:
                    if (scope.Contains(update.RecordName))
                    {
                        return
                            new Expression.RecordUpdateExpression(
                                update.RecordName,
                                Fields(update.Fields, input, output, scope, update: true));
                    }

                    var target = Resolve(new(QueryKind.Value, "", update.RecordName), whole);
                    var fresh = update.RecordName + "__recordUpdateBase";

                    for (var index = 1; scope.Contains(fresh) ||
                        Ask(new(QueryKind.FreshBinding, "", fresh)).Kind is ResolutionKind.Present; index++)
                    {
                        fresh = update.RecordName + "__recordUpdateBase" + index;
                    }

                    var bindingPath =
                        output.Below(static (LetBindingPath child) => new ExpressionPath.LetBinding(0, child));

                    var bodyPath = output.Below(static (ExpressionPath child) => new ExpressionPath.LetBody(child));
                    Project(whole, bindingPath(LetBindingPath.Whole));
                    Project(whole, bindingPath(new LetBindingPath.DestructuringPattern(PatternPath.Whole)));
                    Project(whole, bindingPath(new LetBindingPath.DestructuringBody(ExpressionPath.Whole)));
                    Project(whole, bodyPath(ExpressionPath.Whole));

                    return
                        new Expression.LetExpression(
                            [
                            new LetDeclaration.LetDestructuring(
                                new Pattern.VarPattern(fresh),
                                new Expression.Identifier(target))
                            ],
                            new Expression.RecordUpdateExpression(
                                fresh,
                                Fields(update.Fields, input, bodyPath, scope, update: true)));

                case Expression.LambdaExpression lambda:
                    var parameters = new HashSet<string>();

                    for (var index = 0; index < lambda.Arguments.Count; index++)
                    {
                        BindPattern(
                            lambda.Arguments[index],
                            input.Below((PatternPath child) => new ExpressionPath.LambdaParameter(index, child)),
                            parameters,
                            scope);
                    }

                    return
                        new Expression.LambdaExpression(
                            [
                                .. lambda.Arguments
                                .Select(
                                    (pattern, index) => RewritePattern(
                                        pattern,
                                        input.Below(
                                            (PatternPath child) => new ExpressionPath.LambdaParameter(index, child)),
                                        output.Below(
                                            (PatternPath child) => new ExpressionPath.LambdaParameter(index, child))))
                            ],
                            RewriteExpression(
                                lambda.Expression,
                                input.Below(static (ExpressionPath child) => new ExpressionPath.LambdaBody(child)),
                                output.Below(static (ExpressionPath child) => new ExpressionPath.LambdaBody(child)),
                                scope.Union(parameters)));

                case Expression.CaseExpression cases:
                    return
                        new Expression.CaseExpression(
                            Child(cases.Expression, static child => new ExpressionPath.CaseSubject(child)),
                            [
                                .. cases.Cases
                                .Select(
                                    (branch, index) =>
                                    {
                                        Func<BranchPath, ExpressionPath> edge =
                                            child => new ExpressionPath.CaseBranch(index, child);

                                        var from = input.Below(edge);
                                        var to = output.Below(edge);
                                        Project(from(BranchPath.Whole), to(BranchPath.Whole));
                                        var bindings = new HashSet<string>();

                                        var patternPath =
                                            from.Below(
                                                static (PatternPath child) => new BranchPath.BranchPattern(child));

                                        BindPattern(
                                            branch.Pattern,
                                            patternPath,
                                            bindings,
                                            scope);

                                        return
                                            new Case(
                                                RewritePattern(
                                                    branch.Pattern,
                                                    patternPath,
                                                    to.Below(
                                                        static (PatternPath child) => new BranchPath.BranchPattern(child))),
                                                RewriteExpression(
                                                    branch.Expression,
                                                    from.Below(
                                                        static (ExpressionPath child) => new BranchPath.BranchBody(child)),
                                                    to.Below(
                                                        static (ExpressionPath child) => new BranchPath.BranchBody(child)),
                                                    scope.Union(bindings)));
                                    })
                            ]);

                case Expression.LetExpression let:
                    var locals = new HashSet<string>();

                    for (var index = 0; index < let.Declarations.Count; index++)
                    {
                        var from = input.Below((LetBindingPath child) => new ExpressionPath.LetBinding(index, child));

                        switch (let.Declarations[index])
                        {
                            case LetDeclaration.LetFunction local:
                                Bind(
                                    local.Function.Declaration.Name,
                                    from(new LetBindingPath.InLetImplementation(ImplementationPath.Whole)),
                                    locals,
                                    scope);

                                break;

                            case LetDeclaration.LetDestructuring local:
                                BindPattern(
                                    local.Pattern,
                                    from.Below(
                                        static (PatternPath child) => new LetBindingPath.DestructuringPattern(child)),
                                    locals,
                                    scope);

                                break;

                            default:
                                throw new NotImplementedException(
                                    nameof(Expression) + " does not handle let: " +
                                    let.Declarations[index].GetType().Name);
                        }
                    }

                    var extended = scope.Union(locals);

                    return
                        new Expression.LetExpression(
                            [
                                .. let.Declarations.Select(
                                    (local, index) =>
                                    {
                                        Func<LetBindingPath, ExpressionPath> edge =
                                            child => new ExpressionPath.LetBinding(index, child);

                                        var from = input.Below(edge);
                                        var to = output.Below(edge);
                                        Project(from(LetBindingPath.Whole), to(LetBindingPath.Whole));

                                        return local switch
                                        {
                                            LetDeclaration.LetFunction functionDeclaration =>
                                            (LetDeclaration)new LetDeclaration.LetFunction(
                                                Function(
                                                    functionDeclaration.Function,
                                                    from.Below(
                                                        static (SignaturePath child) => new LetBindingPath.InLetSignature(child)),
                                                    to.Below(
                                                        static (SignaturePath child) => new LetBindingPath.InLetSignature(child)),
                                                    from.Below(
                                                        static (ImplementationPath child) => new LetBindingPath.InLetImplementation(child)),
                                                    to.Below(
                                                        static (ImplementationPath child) => new LetBindingPath.InLetImplementation(child)),
                                                    extended)),

                                            LetDeclaration.LetDestructuring destructuring =>
                                            new LetDeclaration.LetDestructuring(
                                                RewritePattern(
                                                    destructuring.Pattern,
                                                    from.Below(
                                                        static (PatternPath child) => new LetBindingPath.DestructuringPattern(child)),
                                                    to.Below(
                                                        static (PatternPath child) => new LetBindingPath.DestructuringPattern(child))),
                                                RewriteExpression(
                                                    destructuring.Expression,
                                                    from.Below(
                                                        static (ExpressionPath child) => new LetBindingPath.DestructuringBody(child)),
                                                    to.Below(
                                                        static (ExpressionPath child) => new LetBindingPath.DestructuringBody(child)),
                                                    extended)),

                                            _ =>
                                            throw new NotImplementedException(
                                                nameof(Expression) + " does not handle let: " + local.GetType().Name)
                                        };
                                    })
                            ],
                            RewriteExpression(
                                let.Expression,
                                input.Below(static (ExpressionPath child) => new ExpressionPath.LetBody(child)),
                                output.Below(static (ExpressionPath child) => new ExpressionPath.LetBody(child)),
                                extended));

                case Expression.UnitExpr:
                case Expression.StringLiteral:
                case Expression.CharLiteral:
                case Expression.IntegerLiteral:
                case Expression.FloatLiteral:
                case Expression.RecordAccessFunction:
                case Expression.GLSLExpression:
                    return expression;

                default:
                    throw new NotImplementedException(
                        nameof(Expression) + " does not handle expression: " + expression.GetType().Name);
            }
        }
    }
}
