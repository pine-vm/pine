using Pine.Core.Elm.Syntax.Abstract;
using Pine.Core.Internal;
using System;
using System.Collections.Frozen;
using System.Collections.Generic;
using System.Runtime.CompilerServices;

namespace Pine.Core.Elm.Syntax.Interpreter;

public partial class ElmSyntaxInterpreter
{
    /// <summary>
    /// Immutable parameter metadata shared across calls. Pattern lists are treated as immutable,
    /// just like the prepared syntax containing them; neither this cache nor its layouts hold
    /// values from an invocation.
    /// </summary>
    internal sealed class PreparedParameterBindingLayout
    {
        private static readonly ConditionalWeakTable<
            IReadOnlyList<Pattern>,
            PreparedParameterBindingLayout>
            s_layouts = [];

        private static readonly ConditionalWeakTable<
            Pattern,
            PreparedParameterBindingLayout>
            s_patternLayouts = [];

        private readonly IReadOnlyList<Pattern> _patterns;

        private readonly string[] _names;

        private readonly FrozenDictionary<string, int> _slotsByName;

        private readonly int[] _writeSlots;

        private readonly bool _isDirectVarParams;

        internal string? Name0 { get; }

        internal string? Name1 { get; }

        private PreparedParameterBindingLayout(IReadOnlyList<Pattern> patterns)
        {
            _patterns = patterns;

            var names = new List<string>();
            var slots = new Dictionary<string, int>(StringComparer.Ordinal);
            var writeSlots = new List<int>();

            for (var index = 0; index < patterns.Count; ++index)
                CollectWrites(patterns[index], names, slots, writeSlots);

            _names = [.. names];
            _slotsByName = slots.ToFrozenDictionary(StringComparer.Ordinal);
            _writeSlots = [.. writeSlots];

            if (_names.Length > 0)
                Name0 = _names[0];

            if (_names.Length > 1)
                Name1 = _names[1];

            var directVars = patterns.Count == _names.Length;

            if (directVars)
            {
                for (var i = 0; i < patterns.Count; i++)
                {
                    if (patterns[i] is not Pattern.VarPattern)
                    {
                        directVars = false;
                        break;
                    }
                }
            }

            _isDirectVarParams = directVars;
        }

        internal static PreparedParameterBindingLayout ForPatterns(IReadOnlyList<Pattern> patterns) =>
            s_layouts.GetValue(patterns, static source => new PreparedParameterBindingLayout(source));

        internal static PreparedParameterBindingLayout ForPattern(Pattern pattern) =>
            s_patternLayouts.GetValue(pattern, static source => new PreparedParameterBindingLayout([source]));

        internal int BindingCount =>
            _names.Length;

        internal string NameAt(int slot) =>
            _names[slot];

        internal bool TryGetSlot(string name, out int slot) =>
            _slotsByName.TryGetValue(name, out slot);

        internal bool TryMatchAndBind(
            LocalBindingEnvironment parent,
            PineValueInProcess value,
            out LocalBindingEnvironment nextEnvironment)
        {
            var bindingCount = BindingCount;

            if (bindingCount is 0)
            {
                var emptySink = new EmptyPatternBindingSink();

                if (!TryMatchPattern(_patterns[0], value, ref emptySink))
                {
                    nextEnvironment = parent;
                    return false;
                }

                nextEnvironment = parent;
                return true;
            }

            if (bindingCount is 1)
            {
                var sink1 = new Inline1PatternBindingSink();

                if (!TryMatchPattern(_patterns[0], value, ref sink1))
                {
                    nextEnvironment = parent;
                    return false;
                }

                nextEnvironment = parent.CreateChild1(this, sink1.Value0!);
                return true;
            }

            if (bindingCount is 2)
            {
                var sink2 = new Inline2PatternBindingSink(this);

                if (!TryMatchPattern(_patterns[0], value, ref sink2))
                {
                    nextEnvironment = parent;
                    return false;
                }

                nextEnvironment = parent.CreateChild2(this, sink2.Value0!, sink2.Value1!);
                return true;
            }

            var sink = new LazySlotBindingSink(this);

            if (!TryMatchPattern(_patterns[0], value, ref sink))
            {
                nextEnvironment = parent;
                return false;
            }

            nextEnvironment =
                sink.Values is { } boundValues
                ?
                parent.CreateChild(this, boundValues)
                :
                parent;

            return true;
        }

        internal LocalBindingEnvironment BindArguments(
            LocalBindingEnvironment parent,
            IReadOnlyList<PineValueInProcess> arguments)
        {
            var bindingCount = BindingCount;

            if (bindingCount is 0)
            {
                var emptySink = new EmptyPatternBindingSink();

                for (var index = 0; index < _patterns.Count; ++index)
                    BindPattern(_patterns[index], arguments[index], ref emptySink);

                return parent;
            }

            if (bindingCount is 1)
            {
                if (_isDirectVarParams)
                    return parent.CreateChild1(this, arguments[0]);

                var sink1 = new Inline1PatternBindingSink();

                for (var index = 0; index < _patterns.Count; ++index)
                    BindPattern(_patterns[index], arguments[index], ref sink1);

                return parent.CreateChild1(this, sink1.Value0!);
            }

            if (bindingCount is 2)
            {
                if (_isDirectVarParams)
                    return parent.CreateChild2(this, arguments[0], arguments[1]);

                var sink2 = new Inline2PatternBindingSink(this);

                for (var index = 0; index < _patterns.Count; ++index)
                    BindPattern(_patterns[index], arguments[index], ref sink2);

                return parent.CreateChild2(this, sink2.Value0!, sink2.Value1!);
            }

            var values = new PineValueInProcess[bindingCount];

            if (_isDirectVarParams)
            {
                for (var index = 0; index < bindingCount; ++index)
                    values[index] = arguments[index];

                return parent.CreateChild(this, values);
            }

            var sink = new SlotBindingSink(this, values);

            for (var index = 0; index < _patterns.Count; ++index)
                BindPattern(_patterns[index], arguments[index], ref sink);

            return parent.CreateChild(this, values);
        }

        private static void CollectWrites(
            Pattern pattern,
            List<string> names,
            Dictionary<string, int> slots,
            List<int> writeSlots)
        {
            switch (pattern)
            {
                case Pattern.VarPattern variable:
                    AddWrite(variable.Name, names, slots, writeSlots);
                    break;

                case Pattern.AllPattern:
                case Pattern.UnitPattern:
                case Pattern.CharPattern:
                case Pattern.StringPattern:
                case Pattern.IntPattern:
                case Pattern.FloatPattern:
                    break;

                case Pattern.AsPattern alias:
                    CollectWrites(alias.Pattern, names, slots, writeSlots);
                    AddWrite(alias.Name, names, slots, writeSlots);
                    break;

                case Pattern.TuplePattern tuple:
                    for (var index = 0; index < tuple.Elements.Count; ++index)
                        CollectWrites(tuple.Elements[index], names, slots, writeSlots);

                    break;

                case Pattern.ListPattern list:
                    for (var index = 0; index < list.Elements.Count; ++index)
                        CollectWrites(list.Elements[index], names, slots, writeSlots);

                    break;

                case Pattern.UnConsPattern cons:
                    CollectWrites(cons.Head, names, slots, writeSlots);
                    CollectWrites(cons.Tail, names, slots, writeSlots);
                    break;

                case Pattern.RecordPattern record:
                    foreach (var field in record.Fields)
                        AddWrite(field.FieldName, names, slots, writeSlots);

                    break;

                case Pattern.NamedPattern named:

                    // BindPattern intentionally ignores even argument patterns on these tags.
                    if (named.Name.Name is "True" or "False")
                        break;

                    for (var index = 0; index < named.Arguments.Count; ++index)
                        CollectWrites(named.Arguments[index], names, slots, writeSlots);

                    break;

                default:
                    throw new NotImplementedException(
                        "CollectWrites does not handle pattern variant: " + pattern.GetType().Name);
            }
        }

        private static void AddWrite(
            string name,
            List<string> names,
            Dictionary<string, int> slots,
            List<int> writeSlots)
        {
            if (!slots.TryGetValue(name, out var slot))
            {
                slot = names.Count;
                names.Add(name);
                slots.Add(name, slot);
            }

            writeSlots.Add(slot);
        }

        private struct SlotBindingSink(
            PreparedParameterBindingLayout layout,
            PineValueInProcess[] values) : IPatternBindingSink
        {
            private int _nextWrite;

            public void Bind(string name, PineValueInProcess value)
            {
                var slot = layout._writeSlots[_nextWrite++];

                System.Diagnostics.Debug.Assert(layout._names[slot] == name);

                values[slot] = value;
            }
        }

        private struct LazySlotBindingSink(PreparedParameterBindingLayout layout) : IPatternBindingSink
        {
            private int _nextWrite;

            public PineValueInProcess[]? Values { get; private set; }

            public void Bind(string name, PineValueInProcess value)
            {
                var slot = layout._writeSlots[_nextWrite++];

                System.Diagnostics.Debug.Assert(layout._names[slot] == name);

                Values ??= new PineValueInProcess[layout.BindingCount];
                Values[slot] = value;
            }
        }

        private struct Inline1PatternBindingSink : IPatternBindingSink
        {
            public PineValueInProcess? Value0 { get; private set; }

            public void Bind(string name, PineValueInProcess value) => Value0 = value;
        }

        private struct Inline2PatternBindingSink(PreparedParameterBindingLayout layout) : IPatternBindingSink
        {
            private int _nextWrite;

            public PineValueInProcess? Value0 { get; private set; }

            public PineValueInProcess? Value1 { get; private set; }

            public void Bind(string name, PineValueInProcess value)
            {
                var slot = layout._writeSlots[_nextWrite++];

                if (slot is 0)
                    Value0 = value;

                else
                    Value1 = value;
            }
        }

        private readonly struct EmptyPatternBindingSink : IPatternBindingSink
        {
            public void Bind(string name, PineValueInProcess value) =>
                throw new InvalidOperationException("Unexpected pattern binding for zero-binding layout: " + name);
        }
    }

    private interface IPatternBindingSink
    {
        void Bind(string name, PineValueInProcess value);
    }

    private readonly struct DictionaryPatternBindingSink(
        IDictionary<string, PineValueInProcess> bindings) : IPatternBindingSink
    {
        public void Bind(string name, PineValueInProcess value) =>
            bindings[name] = value;
    }
}
