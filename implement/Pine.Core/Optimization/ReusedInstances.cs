using Pine.Core.Bundle;
using Pine.Core.Elm;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using Pine.PineVM;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.Optimization;

/// <summary>
/// Holds references to instances of <see cref="PineValue"/>s and <see cref="ElmValue"/>s
/// reused in popular transformations across the .NET Pine implementation.
/// 
/// This reuse happens solely to improve runtime efficiency, reducing memory usage, heap allocations, and equality checks.
/// </summary>
public record ReusedInstances(
    System.Func<IEnumerable<Expression>> LoadExpressionRootsSource)
{
    /// <summary>
    /// Provides the process-wide cache of reused Pine, Elm, and expression instances loaded during startup.
    /// </summary>
    public static readonly ReusedInstances Instance =
        new(LoadExpressionRootsSource: ExpressionsSource);

    /// <summary>
    /// Gets the embedded declarations bundle used to initialize the reuse caches when it is available.
    /// </summary>
    public BundledDeclarations? BundledDeclarations { private set; get; }

    /// <summary>
    /// Gets reused Pine list instances keyed by their structural list representation.
    /// </summary>
    public FrozenDictionary<PineValue.ListValue.ListValueStruct, PineValue.ListValue>? ListValues { private set; get; }

    /// <summary>
    /// Gets reused single-item list instances keyed by their sole element value.
    /// </summary>
    public FrozenDictionary<PineValue, PineValue.ListValue>? SingletonListValues { private set; get; }

    /// <summary>
    /// Gets the reused expression instances rebuilt to share reused literals and subexpressions.
    /// </summary>
    public FrozenSet<Expression>? Expressions { private set; get; }

    /// <summary>
    /// Gets reused literal-expression instances keyed by the Pine value they embed.
    /// </summary>
    public FrozenDictionary<PineValue, Expression.Litral>? LiteralExpressions { private set; get; }

    internal FrozenDictionary<Expression.List.ListStruct, Expression.List>? ListExpressions { private set; get; }

    internal FrozenDictionary<Expression.Conditional.ConditionalStruct, Expression.Conditional>? ConditionalExpressions { private set; get; }

    /// <summary>
    /// Gets cached encodings from reused expressions to their Pine list representation.
    /// </summary>
    public FrozenDictionary<Expression, PineValue.ListValue>? ExpressionEncodings { private set; get; }

    /// <summary>
    /// Gets cached decodings from Pine list-encoded expressions back to reused expression instances.
    /// </summary>
    public FrozenDictionary<PineValue.ListValue, Expression>? ExpressionDecodings { private set; get; }

    /// <summary>
    /// Gets the reused Elm values covered by the compiler-oriented cache.
    /// </summary>
    public FrozenSet<ElmValue>? ElmValues { private set; get; }

    /// <summary>
    /// Gets mappings from reused Elm values back to the Pine values the Elm compiler convention would decode from them.
    /// </summary>
    public FrozenDictionary<ElmValue, PineValue>? ElmValueDecodedAsInElmCompiler { private set; get; }

    /// <summary>
    /// Gets mappings from reused Pine values to the Elm values produced by the Elm compiler's encoding convention.
    /// </summary>
    public FrozenDictionary<PineValue, ElmValue>? ElmValueEncodedAsInElmCompiler { private set; get; }

    internal FrozenDictionary<ElmValue.ElmTag.ElmTagStruct, ElmValue.ElmTag>? ElmTagValues { private set; get; }

    /// <summary>
    /// Gets cached decodings from standard Pine-encoded Elm values back to reused Elm value instances.
    /// </summary>
    public FrozenDictionary<PineValue, ElmValue>? ElmValueDecoding { private set; get; }

    /// <summary>
    /// Gets cached encodings from reused Elm values into the standard Pine representation.
    /// </summary>
    public FrozenDictionary<ElmValue, PineValue>? ElmValueEncoding { private set; get; }


    static ReusedInstances()
    {
        Instance.BuildFromEmbedded();
    }

    /// <summary>
    /// Enumerates the popular expression roots that seed the reused-expression cache.
    /// </summary>
    public static IEnumerable<Expression> ExpressionsSource()
    {
        foreach (var namedExpression in PopularExpression.BuildPopularExpressionDictionary())
        {
            yield return namedExpression.Value;
        }
    }


    const string expectedInCompilerKey = "expected-in-compiler-container";

    /// <summary>
    /// Builds the named Pine values that are persisted in the embedded reused-values bundle.
    /// </summary>
    public static IReadOnlyDictionary<string, PineValue> PrebuildListEntries(
        PineListValueReusedInstances source)
    {
        var (_, allBlobs) =
            PineValue.CollectAllComponentsFromRoots(
                [
                .. source.PineValueLists.Values,
                ..source.ValuesExpectedInCompilerLists,
                ..source.ValuesExpectedInCompilerBlobs
                ]);

        var mutatedBlobsDict = new Dictionary<PineValue.BlobValue, string>();

        var listsOrdered =
            source.PineValueLists.Values
            .Concat(source.ValuesExpectedInCompilerLists)
            .Distinct()
            .OrderBy(l => l.NodesCount)
            .ToList();

        var mutatedDict =
            new Dictionary<string, PineValue>
            {
                [expectedInCompilerKey] =
                PineValue.List(
                    [
                    .. source.ValuesExpectedInCompilerBlobs
                    .Cast<PineValue>(),
                    .. source.ValuesExpectedInCompilerLists,
                    ])
            };

        mutatedDict["other-reused"] =
            PineValue.List(
                [
                PineValue.List([..source.PineValueLists.Values]),
                PineValue.List([..source.ValuesExpectedInCompilerLists]),
                PineValue.List([..source.ValuesExpectedInCompilerBlobs]),
                ]);

        return mutatedDict;
    }

    /// <summary>
    /// Loads prebuilt reused Pine values from the embedded bundle when available, or rebuilds them from expression roots.
    /// The fallback must not derive compiler leaf keys, because compiler initialization itself depends on this cache.
    /// </summary>
    public static PineListValueReusedInstances LoadPrecompiledFromEmbeddedOrDefault(
        System.Func<IEnumerable<Expression>> loadExpressionRootsSource,
        BundledDeclarations? bundledDeclarations) =>
        LoadEmbeddedPrebuilt(bundledDeclarations)
        .Extract(
            err =>
            {
                System.Console.Error.WriteLine("Failed loading from embedded resource: " + err);

                return
                    BuildPineListValueReusedInstances(
                        loadExpressionRootsSource(),
                        additionalRoots: []);
            });

    private static Result<string, PineListValueReusedInstances> LoadEmbeddedPrebuilt(
        BundledDeclarations? bundledDeclarations)
    {
        if (bundledDeclarations is not { } embeddedDecls)
        {
            return "No embedded declarations available";
        }

        return LoadFromPrebuilt(embeddedDecls);
    }

    private static PineListValueReusedInstances LoadFromPrebuilt(
        BundledDeclarations bundledDeclarations)
    {
        var valuesExpectedInCompilerContainer =
            bundledDeclarations.EmbeddedDeclarations[expectedInCompilerKey];

        if (valuesExpectedInCompilerContainer is not PineValue.ListValue valuesExpectedInCompilerList)
        {
            throw new System.Exception(
                "Did not find container with key " + expectedInCompilerKey);
        }

        var listValuesExpectedInCompiler = new HashSet<PineValue.ListValue>();

        var blobValuesExpectedInCompiler = new HashSet<PineValue.BlobValue>();

        for (var i = 0; i < valuesExpectedInCompilerList.Items.Length; ++i)
        {
            var item = valuesExpectedInCompilerList.Items.Span[i];

            if (item is PineValue.ListValue listValue)
            {
                listValuesExpectedInCompiler.Add(listValue);
            }
            else if (item is PineValue.BlobValue blobValue)
            {
                blobValuesExpectedInCompiler.Add(blobValue);
            }
        }

        var valueListsDict =
            new Dictionary<PineValue.ListValue.ListValueStruct, PineValue.ListValue>(
                bundledDeclarations.DecodedSequence.Count);

        foreach (var item in bundledDeclarations.DecodedSequence)
        {
            if (item is not PineValue.ListValue listValue)
                continue;

            valueListsDict[new PineValue.ListValue.ListValueStruct(listValue)] = listValue;
        }

        return
            new PineListValueReusedInstances(
                ValuesExpectedInCompilerLists: listValuesExpectedInCompiler,
                ValuesExpectedInCompilerBlobs: blobValuesExpectedInCompiler,
                PineValueLists: valueListsDict);
    }

    /// <summary>
    /// Groups the list and blob values that should be reused across compiler-related Pine value graphs.
    /// </summary>
    public record PineListValueReusedInstances
    {
        /// <summary>
        /// Gets the reused list values that commonly appear in compiler-produced Pine structures.
        /// </summary>
        public IReadOnlySet<PineValue.ListValue> ValuesExpectedInCompilerLists { get; init; }

        /// <summary>
        /// Gets the reused blob values that commonly appear in compiler-produced Pine structures.
        /// </summary>
        public IReadOnlySet<PineValue.BlobValue> ValuesExpectedInCompilerBlobs { get; init; }

        /// <summary>
        /// Gets the structurally keyed table of reusable Pine list instances.
        /// </summary>
        public IReadOnlyDictionary<PineValue.ListValue.ListValueStruct, PineValue.ListValue> PineValueLists { get; init; }

        /// <summary>
        /// Constructs a grouping of reusable list and blob values from their reused sets and the structurally keyed list table.
        /// </summary>
        public PineListValueReusedInstances(
            IReadOnlySet<PineValue.ListValue> ValuesExpectedInCompilerLists,
            IReadOnlySet<PineValue.BlobValue> ValuesExpectedInCompilerBlobs,
            IReadOnlyDictionary<PineValue.ListValue.ListValueStruct, PineValue.ListValue> PineValueLists)
        {
            this.ValuesExpectedInCompilerLists = ValuesExpectedInCompilerLists;
            this.ValuesExpectedInCompilerBlobs = ValuesExpectedInCompilerBlobs;
            this.PineValueLists = PineValueLists;
        }

        /// <summary>
        /// Deconstructs this grouping into its reused list and blob sets and the structurally keyed list table.
        /// </summary>
        public void Deconstruct(
            out IReadOnlySet<PineValue.ListValue> ValuesExpectedInCompilerLists,
            out IReadOnlySet<PineValue.BlobValue> ValuesExpectedInCompilerBlobs,
            out IReadOnlyDictionary<PineValue.ListValue.ListValueStruct, PineValue.ListValue> PineValueLists)
        {
            ValuesExpectedInCompilerLists = this.ValuesExpectedInCompilerLists;
            ValuesExpectedInCompilerBlobs = this.ValuesExpectedInCompilerBlobs;
            PineValueLists = this.PineValueLists;
        }
    }

    /// <summary>
    /// Builds compiler-oriented sets of reusable Pine list and blob values from expressions and additional Pine roots.
    /// </summary>
    public static PineListValueReusedInstances BuildPineListValueReusedInstances(
        IEnumerable<Expression> expressionRootsSource,
        IEnumerable<PineValue> additionalRoots)
    {
        var rowStringValue =
            StringEncoding.ValueFromString("row");

        var columnStringValue =
            StringEncoding.ValueFromString("column");

        IReadOnlyList<PineValue.ListValue> listsFromElmSyntaxLocations =
            [
            ..Enumerable.Range(0, 1600)
            .SelectMany(
                index =>
                {
                    var intValue = IntegerEncoding.EncodeSignedInteger(index);

                    /*
                     * These fields appear as parts of records returned from the Elm syntax parser.
                     * */
                    return
                        (IReadOnlyList<PineValue.ListValue>)
                        [
                        PineValue.List([rowStringValue, intValue]),
                        PineValue.List([columnStringValue, intValue])
                        ];
                })
            ];

        var valueRootsFromProgramsSorted =
            listsFromElmSyntaxLocations
            .Concat(expressionRootsSource.Select(ExpressionEncoding.EncodeExpressionAsValue))
            .Concat(PopularExpression.BuildPopularValueDictionary().Values)
            .OrderBy(pineValue => pineValue is PineValue.ListValue listValue ? listValue.NodesCount : 0)
            .ToList();

        var (valuesExpectedInCompilerLists, valuesExpectedInCompilerBlobs) =
            PineValue.CollectAllComponentsFromRoots(valueRootsFromProgramsSorted);

        IReadOnlyDictionary<PineValue.ListValue.ListValueStruct, PineValue.ListValue> PineValueLists;

        {
            var tempEncodingDict = new Dictionary<PineValue, ElmValue>(valueRootsFromProgramsSorted.Count);

            foreach (var valueInCompiler in valueRootsFromProgramsSorted)
            {
                var encodedInCompilerElm =
                    ElmValueInterop.PineValueEncodedAsInElmCompiler(
                        valueInCompiler,
                        tempEncodingDict,
                        reportNewEncoding:
                        (pineValue, encoding) => tempEncodingDict.TryAdd(pineValue, encoding));

                tempEncodingDict[valueInCompiler] = encodedInCompilerElm;
            }

            var sourceElmValues =
                tempEncodingDict.Values
                .Concat(PopularValues.PopularElmValuesSource());

            var sourceElmValuesByDepth =
                GroupValuesByDepth(sourceElmValues)
                .OrderBy(kvp => kvp.Key)
                .ToList();

            var tempElmValueEncodingDict =
                new Dictionary<ElmValue, PineValue>(sourceElmValuesByDepth.Sum(group => group.Value.Count));

            foreach (var depthGroup in sourceElmValuesByDepth)
            {
                foreach (var elmValue in depthGroup.Value)
                {
                    tempElmValueEncodingDict[elmValue] =
                        Elm.ElmValueEncoding.ElmValueAsPineValue(
                            elmValue,
                            tempElmValueEncodingDict,
                            reportNewEncoding:
                            (elmValue, encoding) => tempElmValueEncodingDict.TryAdd(elmValue, encoding));
                }
            }

            var (allListsComponents, _) =
                PineValue.CollectAllComponentsFromRoots(
                    valuesExpectedInCompilerLists
                    .Concat(tempElmValueEncodingDict.Values)
                    .Concat(additionalRoots));

            var allListComponentsByDepthSorted =
                allListsComponents
                .GroupBy(c => c.MaxDepth)
                .OrderBy(g => g.Key)
                .ToArray();

            var reusedListsDictInConstruction =
                new Dictionary<PineValue.ListValue, PineValue.ListValue>(allListsComponents.Count);

            foreach (var depthGroup in allListComponentsByDepthSorted)
            {
                foreach (var oldInstance in depthGroup)
                {
                    /*
                     * Since we are iterating in order of increasing size and all components,
                     * all the elements of the current list have already been rebuilt.
                     * Thus, we only need to rebuild shallowly the current list.
                     * */

                    var rebuiltItems = oldInstance.Items.ToArray();

                    for (var i = 0; i < rebuiltItems.Length; i++)
                    {
                        var listItem = rebuiltItems[i];

                        if (listItem is not PineValue.ListValue oldItemAsList)
                            continue;

                        listItem = reusedListsDictInConstruction[oldItemAsList];

                        rebuiltItems[i] = listItem;
                    }

                    var rebuilt =
                        PineValue.List(rebuiltItems);

                    reusedListsDictInConstruction[rebuilt] = rebuilt;
                }
            }

            PineValueLists =
                reusedListsDictInConstruction
                .ToFrozenDictionary(
                    keySelector: asRef => new PineValue.ListValue.ListValueStruct(asRef.Key.Items),
                    elementSelector: asRef => asRef.Value);
        }

        return
            new PineListValueReusedInstances(
                valuesExpectedInCompilerLists,
                valuesExpectedInCompilerBlobs,
                PineValueLists);
    }

    private void BuildFromEmbedded()
    {
        BundledDeclarations =
            BundledDeclarations.LoadFromEmbedded(System.Reflection.Assembly.GetExecutingAssembly());

        {
            /*
             * TODO: Temporary workaround to be removed when LoadPrecompiledFromEmbeddedOrDefault does
             * not anymore (transitively) depend on `ReusedInstance`
             * */

            ListValues = FrozenDictionary<PineValue.ListValue.ListValueStruct, PineValue.ListValue>.Empty;
        }

        var loadedPineListValues =
            LoadPrecompiledFromEmbeddedOrDefault(
                ExpressionsSource,
                BundledDeclarations);

        ListValues =
            BuildListValuesFromBundledListValues(loadedPineListValues.PineValueLists);

        SingletonListValues =
            ListValues
            .Where(kvp => kvp.Value.Items.Length is 1)
            .ToFrozenDictionary(
                keySelector: kvp => kvp.Value.Items.Span[0],
                elementSelector: kvp => kvp.Value);

        var blobValuesExpectedInCompiler =
            PineValue.ReusedBlobInstances
            .Concat(loadedPineListValues.ValuesExpectedInCompilerBlobs)
            .ToList();

        var listValuesExpectedInCompilerByDepth =
            loadedPineListValues.ValuesExpectedInCompilerLists
            .Where(list => list.MaxDepth < 100 && list.NodesCount < 10_000)
            .GroupBy(listValue => listValue.MaxDepth)
            .OrderBy(g => g.Key)
            .ToList();

        var valuesExpectedInCompilerSorted =
            blobValuesExpectedInCompiler
            .Cast<PineValue>()
            .Concat(listValuesExpectedInCompilerByDepth.SelectMany(g => g))
            .ToList();

        {
            /*
             * For the expression instances, we rebuild the collection again, because the literal expressions should
             * reused the value instances we just built.
             * */

            var expressionsRoots =
                LoadExpressionRootsSource().ToList();

            var allExpressionDescendants =
                Expression.CollectAllComponentsFromRoots(expressionsRoots);

            var allDescendantsOrdered =
                allExpressionDescendants
                .OrderBy(expression => expression.SubexpressionCount)
                .ToList();

            var reusedInstancesInConstruction = new Dictionary<Expression, Expression>(allExpressionDescendants.Count);

            Expression ReuseInstance(Expression expression) =>
                reusedInstancesInConstruction[expression];

            foreach (var descendant in allDescendantsOrdered)
            {
                var instanceToReuse =
                    descendant switch
                    {
                        Expression.List listExpression =>
                        Expression.ListInst([.. listExpression.Items.Select(ReuseInstance)]),

                        Expression.Conditional conditionalExpression =>
                        Expression.ConditionalInst(
                            condition: ReuseInstance(conditionalExpression.Condition),
                            falseBranch: ReuseInstance(conditionalExpression.FalseBranch),
                            trueBranch: ReuseInstance(conditionalExpression.TrueBranch)),

                        _ =>
                        descendant
                    };

                reusedInstancesInConstruction[instanceToReuse] = instanceToReuse;
            }

            Expressions =
                reusedInstancesInConstruction
                .Select(kvp => kvp.Value)
                .ToFrozenSet();

            LiteralExpressions =
                Expressions
                .OfType<Expression.Litral>()
                .ToFrozenDictionary(
                    keySelector: literal => literal.Value,
                    elementSelector: literal => literal);

            ListExpressions =
                Expressions
                .OfType<Expression.List>()
                .ToFrozenDictionary(
                    keySelector: list => new Expression.List.ListStruct(list.Items),
                    elementSelector: list => list);

            ConditionalExpressions =
                Expressions
                .OfType<Expression.Conditional>()
                .ToFrozenDictionary(
                    keySelector:
                    conditional => new Expression.Conditional.ConditionalStruct(
                        condition: conditional.Condition,
                        falseBranch: conditional.FalseBranch,
                        trueBranch: conditional.TrueBranch),
                    elementSelector: conditional => conditional);
        }

        {
            var encodedDict = new Dictionary<Expression, PineValue.ListValue>(Expressions.Count);
            var decodedDict = new Dictionary<PineValue.ListValue, Expression>(Expressions.Count);

            foreach (var expression in Expressions)
            {
                if (ExpressionEncoding.EncodeExpressionAsValue(expression) is not PineValue.ListValue encoded)
                    throw new System.InvalidOperationException("Only canonical expressions can be prebuilt.");

                if (!encodedDict.ContainsKey(expression))
                {
                    encodedDict[expression] = encoded;
                }

                if (!decodedDict.ContainsKey(encoded))
                {
                    decodedDict[encoded] = expression;
                }
            }

            ExpressionEncodings =
                encodedDict.ToFrozenDictionary();

            ExpressionDecodings =
                decodedDict.ToFrozenDictionary();
        }

        {
            var coveredElmValues =
                CollectAllComponentsFromRoots(
                    ProduceElmValuesEncodedInCompiler(valuesExpectedInCompilerSorted));

            var coveredElmValuesByDepth =
                GroupValuesByDepth(coveredElmValues)
                .OrderBy(kvp => kvp.Key)
                .ToList();

            var elmValueReusedInstances = new Dictionary<ElmValue, ElmValue>(coveredElmValues.Count);

            foreach (var elmValue in coveredElmValuesByDepth[0].Value)
            {
                elmValueReusedInstances[elmValue] = elmValue;
            }

            foreach (var depthGroup in coveredElmValuesByDepth.Skip(1))
            {
                foreach (var elmValue in depthGroup.Value)
                {
                    var rebuiltInstance =
                        elmValue switch
                        {
                            ElmValue.ElmChar elmChar =>
                            elmValue,

                            ElmValue.ElmInteger elmInteger =>
                            ElmValue.Integer(elmInteger.Value),

                            ElmValue.ElmString elmString =>
                            ElmValue.StringInstance(elmString.Value),

                            ElmValue.ElmList elmList =>
                            ElmValue.ListInstance(
                                [.. elmList.Items.Select(item => elmValueReusedInstances[item])]),

                            ElmValue.ElmRecord elmRecord =>
                            new ElmValue.ElmRecord(
                                [
                                .. elmRecord.Fields.Select(kvp => (kvp.FieldName, elmValueReusedInstances[kvp.Value]))
                                ]),

                            ElmValue.ElmTag elmTag =>
                            ElmValue.TagInstance(
                                tagName: elmTag.TagName,
                                arguments: [.. elmTag.Arguments.Select(arg => elmValueReusedInstances[arg])]),

                            ElmValue.ElmInternal elmInternal =>
                            elmValue,

                            _ =>
                            throw new System.NotImplementedException(
                                "Unexpected ElmValue type: " + elmValue.GetType())
                        };

                    elmValueReusedInstances[rebuiltInstance] = rebuiltInstance;
                }
            }

            ElmValues =
                elmValueReusedInstances.Values.ToFrozenSet();

            ElmTagValues =
                elmValueReusedInstances.Values
                .OfType<ElmValue.ElmTag>()
                .ToFrozenDictionary(
                    keySelector: tag => new ElmValue.ElmTag.ElmTagStruct(tag.TagName, tag.Arguments),
                    elementSelector: tag => tag);

            var encodedForCompilerDict = new Dictionary<PineValue, ElmValue>(valuesExpectedInCompilerSorted.Count);

            foreach (var pineValueBeforeRef in valuesExpectedInCompilerSorted)
            {
                var pineValue = ReusedInstance(pineValueBeforeRef);

                if (pineValue is null)
                {
                    if (pineValueBeforeRef is PineValue.BlobValue blobValue && 2 < blobValue.Bytes.Length)
                    {
                        pineValue = pineValueBeforeRef;
                    }
                    else
                    {
                        throw new System.Exception(
                            "Expected reusable instance already set up for " + pineValueBeforeRef);
                    }
                }

                var reusedElmValue =
                    ElmValueInterop.PineValueEncodedAsInElmCompiler(
                        pineValue,
                        encodedForCompilerDict,
                        reportNewEncoding:
                        (pineValue, encoding) => encodedForCompilerDict.TryAdd(pineValue, encoding));

                {
                    ElmValues.TryGetValue(reusedElmValue, out var refFromDict);

                    if (!ReferenceEquals(refFromDict, reusedElmValue))
                    {
                        throw new System.Exception(
                            "Unexpected difference in references: " + refFromDict + " /= " + reusedElmValue);
                    }
                }

                encodedForCompilerDict[pineValue] = reusedElmValue;
            }

            ElmValueEncodedAsInElmCompiler =
                encodedForCompilerDict.ToFrozenDictionary();

            ElmValueDecodedAsInElmCompiler =
                encodedForCompilerDict
                .ToFrozenDictionary(
                    keySelector: kvp => kvp.Value,
                    elementSelector: kvp => kvp.Key);
        }

        {
            var encodedDict = new Dictionary<ElmValue, PineValue>(ElmValues.Count);

            var elmValuesByDepth =
                GroupValuesByDepth(ElmValues)
                .OrderBy(kvp => kvp.Key)
                .ToList();

            foreach (var depthGroup in elmValuesByDepth)
            {
                foreach (var elmValue in depthGroup.Value)
                {
                    encodedDict[elmValue] =
                        Elm.ElmValueEncoding.ElmValueAsPineValue(
                            elmValue,
                            encodedDict,
                            reportNewEncoding:
                            (elmValue, encoding) => encodedDict.TryAdd(elmValue, encoding));
                }
            }

            ElmValueEncoding =
                encodedDict.ToFrozenDictionary();

            ElmValueDecoding =
                encodedDict
                .ToFrozenDictionary(
                    keySelector: kvp => kvp.Value,
                    elementSelector: kvp => kvp.Key);
        }
    }

    private static IReadOnlyDictionary<int, IReadOnlyList<ElmValue>> GroupValuesByDepth(IEnumerable<ElmValue> values)
    {
        var builderDict = new Dictionary<int, List<ElmValue>>();

        foreach (var value in values)
        {
            if (!builderDict.TryGetValue(value.MaxDepth, out var builder))
            {
                builder = [];
                builderDict[value.MaxDepth] = builder;
            }

            builder.Add(value);
        }

        return
            builderDict
            .ToDictionary(
                kvp => kvp.Key,
                kvp => (IReadOnlyList<ElmValue>)[.. kvp.Value]);
    }

    /// <summary>
    /// Merges bundled reusable list instances with the string-derived list values that can be reconstructed locally.
    /// </summary>
    public static FrozenDictionary<PineValue.ListValue.ListValueStruct, PineValue.ListValue>
        BuildListValuesFromBundledListValues(
        IReadOnlyDictionary<PineValue.ListValue.ListValueStruct, PineValue.ListValue> bundledPineValueLists)
    {
        /*
         * Instances based on strings are simple to merge separately:
         * We don't need to store them in the compact build, because they never dependent on the other list instances.
         * */
        var pineListValuesFromStrings =
            PopularValues.PopularStrings
            .Select(StringEncoding.ValueFromString_2024)
            .Cast<PineValue.ListValue>()
            .ToFrozenDictionary(
                keySelector: sv => new PineValue.ListValue.ListValueStruct(sv),
                elementSelector: sv => sv);

        return
            pineListValuesFromStrings.Concat(bundledPineValueLists)
            .ToFrozenDictionary();
    }

    /// <summary>
    /// Test for internal consistency in the reused instances. Only to be invoked for the purpose of testing.
    /// </summary>
    public void AssertReferenceEquality()
    {
        var listValues =
            ListValues ?? throw new System.NullReferenceException();

        var elmValues =
            ElmValues ?? throw new System.NullReferenceException();

        var expressions =
            Expressions ?? throw new System.NullReferenceException();

        var expressionEncodings =
            ExpressionEncodings ?? throw new System.NullReferenceException();

        var expressionDecodings =
            ExpressionDecodings ?? throw new System.NullReferenceException();

        var elmValueDecodedAsInElmCompiler =
            ElmValueDecodedAsInElmCompiler ?? throw new System.NullReferenceException();

        var elmValueEncodedAsInElmCompiler =
            ElmValueEncodedAsInElmCompiler ?? throw new System.NullReferenceException();

        static void AssertReferenceEqual<T>(T? refA, T? refB)
            where T : class
        {
            if (ReferenceEquals(refA, refB))
                return;

            throw new System.Exception(
                "Unexpected difference in references: " +
                (refA is null ? "null" : refA) +
                " /= " +
                (refB is null ? "null" : refB));
        }

        foreach (var expressionEncoded in expressionEncodings)
        {
            expressions.TryGetValue(
                expressionEncoded.Key,
                out var fromReusedExpressions);

            AssertReferenceEqual(
                fromReusedExpressions,
                expressionEncoded.Key);

            listValues.TryGetValue(
                new PineValue.ListValue.ListValueStruct(expressionEncoded.Value.Items),
                out var fromReusedListValues);

            AssertReferenceEqual(
                fromReusedListValues,
                expressionEncoded.Value);
        }

        foreach (var expressionDecoded in expressionDecodings)
        {
            expressions.TryGetValue(
                expressionDecoded.Value,
                out var fromReusedExpr);

            AssertReferenceEqual(
                fromReusedExpr,
                expressionDecoded.Value);

            listValues.TryGetValue(
                new PineValue.ListValue.ListValueStruct(expressionDecoded.Key.Items),
                out var fromReusedListValues);

            AssertReferenceEqual(
                fromReusedListValues,
                expressionDecoded.Key);
        }

        foreach (var elmValueDecoded in elmValueDecodedAsInElmCompiler)
        {
            elmValues.TryGetValue(elmValueDecoded.Key, out var fromElmValues);

            AssertReferenceEqual(fromElmValues, elmValueDecoded.Key);

            if (elmValueDecoded.Value is PineValue.ListValue listValue)
            {
                listValues.TryGetValue(
                    new PineValue.ListValue.ListValueStruct(listValue.Items),
                    out var fromPineValues);

                AssertReferenceEqual(fromPineValues, elmValueDecoded.Value);
            }
        }

        foreach (var elmValueEncoded in elmValueEncodedAsInElmCompiler)
        {
            elmValues.TryGetValue(elmValueEncoded.Value, out var fromElmValues);

            AssertReferenceEqual(fromElmValues, elmValueEncoded.Value);

            if (elmValueEncoded.Key is PineValue.ListValue elmList)
            {
                listValues.TryGetValue(
                    new PineValue.ListValue.ListValueStruct(elmList.Items),
                    out var fromPineValues);

                AssertReferenceEqual(fromPineValues, elmValueEncoded.Key);
            }
        }
    }

    /// <summary>
    /// Returns a reused instance of the given <see cref="PineValue"/> if it exists.
    /// </summary>
    public PineValue? ReusedInstance(PineValue pineValue)
    {
        if (pineValue is PineValue.BlobValue blobValue)
        {
            if (PineValue.ReusedBlobInstances.TryGetValue(blobValue, out var reused))
                return reused;

            return null;
        }

        if (pineValue is PineValue.ListValue listValue)
        {
            if (listValue.Items.Length is 0)
                return PineValue.EmptyList;

            var listValues =
                ListValues ?? throw new System.NullReferenceException();

            if (listValues.TryGetValue(new PineValue.ListValue.ListValueStruct(listValue.Items), out var reused))
                return reused;

            return null;
        }

        throw new System.NotImplementedException(
            "Unexpected type: " + pineValue.GetType());
    }

    private ElmValue? ReusedInstance(ElmValue elmValue)
    {
        if (ElmValues?.TryGetValue(elmValue, out var reusedInstance) ?? false)
        {
            return reusedInstance;
        }

        return elmValue;
    }

    /// <summary>
    /// Collect all <see cref="ElmValue"/> instances reachable from the given roots.
    /// </summary>
    public static IReadOnlySet<ElmValue> CollectAllComponentsFromRoots(
        IEnumerable<ElmValue> roots)
    {
        roots.TryGetNonEnumeratedCount(out var rootCount);
        var componentValues = new HashSet<ElmValue>(rootCount);

        var stack = new Stack<ElmValue>(roots);

        while (stack.TryPop(out var elmValue))
        {
            if (!componentValues.Add(elmValue))
                continue;

            var childItems =
                elmValue switch
                {
                    ElmValue.ElmInteger =>
                    [],

                    ElmValue.ElmChar =>
                    [],

                    ElmValue.ElmString =>
                    [],

                    ElmValue.ElmList elmList =>
                    elmList.Items,

                    ElmValue.ElmRecord elmRecord =>
                    [.. elmRecord.Fields.Select(kvp => kvp.Value)],

                    ElmValue.ElmTag elmTag =>
                    elmTag.Arguments,

                    ElmValue.ElmInternal =>
                    [],

                    _ =>
                    throw new System.NotImplementedException(
                        "Unexpected ElmValue type: " + elmValue.GetType())
                };

            foreach (var item in childItems)
            {
                stack.Push(item);
            }
        }

        return componentValues;
    }

    private static IEnumerable<ElmValue> ProduceElmValuesEncodedInCompiler(
        IEnumerable<PineValue> pineValues)
    {
        pineValues.TryGetNonEnumeratedCount(out var rootCount);
        var encodedForCompilerDict = new Dictionary<PineValue, ElmValue>(rootCount);

        /*
         * Encode the smaller values first, so that the larger values can reuse the instances of smaller values.
         * */

        var pineBlobs =
            pineValues
            .OfType<PineValue.BlobValue>()
            .ToList();

        var pineListsByDepth =
            pineValues
            .OfType<PineValue.ListValue>()
            .GroupBy(listValue => listValue.MaxDepth)
            .OrderBy(g => g.Key)
            .ToList();

        foreach (var pineValue in pineBlobs)
        {
            var pineValueEncoded =
                ElmValueInterop.PineValueEncodedAsInElmCompiler(
                    pineValue,
                    additionalReusableEncodings: encodedForCompilerDict,
                    reportNewEncoding:
                    (pineValue, encoding) => encodedForCompilerDict.TryAdd(pineValue, encoding));

            encodedForCompilerDict[pineValue] = pineValueEncoded;
        }

        foreach (var depthGroup in pineListsByDepth)
        {
            foreach (var pineValue in depthGroup)
            {
                var pineValueEncoded =
                    ElmValueInterop.PineValueEncodedAsInElmCompiler(
                        pineValue,
                        additionalReusableEncodings: encodedForCompilerDict,
                        reportNewEncoding:
                        (pineValue, encoding) => encodedForCompilerDict.TryAdd(pineValue, encoding));

                encodedForCompilerDict[pineValue] = pineValueEncoded;
            }
        }

        return encodedForCompilerDict.Values;
    }

}
