using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System.Collections.Generic;

namespace Pine.Core.Runtime;

/// <summary>
/// Borrows a concrete or in-process value. Descending through concrete code does not
/// allocate a wrapper for each tag, builtin name and child expression.
/// </summary>
internal readonly struct ValueView
{
    private readonly PineValue? _concrete;

    private readonly PineValueInProcess? _inProcess;

    internal ValueView(PineValue value) => _concrete = value;

    internal ValueView(PineValueInProcess value) => _inProcess = value;

    internal PineValue? Concrete => _concrete ?? _inProcess?.EvaluatedOrNull;

    internal PineValueInProcess ToInProcess() => _inProcess ?? PineValueInProcess.Create(_concrete!);

    // A blob cannot be an expression or an argument frame.
    internal int ListLength =>
        Concrete switch
        {
            PineValue.ListValue list => list.Items.Length,
            PineValue.BlobValue => -1,

            _ =>
            _inProcess!.IsList() ? _inProcess.GetLength() : -1
        };

    // Caller has established the arity. Slices and concatenations can expose concrete
    // segments even when their enclosing list has never been materialized.
    internal ValueView Item(int index)
    {
        if (_concrete is PineValue.ListValue concrete)
            return new(concrete.Items.Span[index]);

        if (_inProcess!.ListItemsOrNull() is { } items)
            return new(items[index]);

        if (_inProcess.EvaluatedOrNull is PineValue.ListValue list)
            return new(list.Items.Span[index]);

        var source = new PineValueInProcess.ListTraversalSource(_inProcess);

        if (source.DeferredItems is { } deferred)
            return new(deferred[index]);

        var segment = source.Segment(index, out var offset);
        return new(segment.Span[offset]);
    }

    // A repeated operand can be shared without normalizing either side.
    internal bool SameExpression(ValueView other) =>
        (_inProcess is not null && ReferenceEquals(_inProcess, other._inProcess)) ||
        (Concrete is { } value && value == other.Concrete);

    // Recursion is bounded by the fixed catalog entry, never by the input program.
    // Do not flatten constructed code just to decide whether an optimization applies.
    internal bool MatchesConstant(PineValue expected)
    {
        if (Concrete is { } concrete)
            return concrete == expected;

        if (expected is PineValue.BlobValue blob)
        {
            return
                _inProcess!.IsBlob() && _inProcess.GetLength() == blob.Bytes.Length &&
                PineValueInProcess.AreEqual(_inProcess, blob);
        }

        var items = ((PineValue.ListValue)expected).Items.Span;

        if (ListLength != items.Length)
            return false;

        for (var i = 0; i < items.Length; ++i)
        {
            if (!Item(i).MatchesConstant(items[i]))
                return false;
        }

        return true;
    }

    // VM parameter paths stand for repeated head(skip(...)). Unlike structural
    // list paths, these can select bytes, including an empty blob past the end.
    internal PineValueInProcess Project(IReadOnlyList<int> path, int start = 0)
    {
        var value = this;

        for (var i = start; i < path.Count; i++)
        {
            var index = System.Math.Max(0, path[i]);

            var length = value.ListLength;

            if (length >= 0)
            {
                if (index >= length)
                    return PineValueInProcess.EmptyList;

                value = value.Item(index);
            }
            else
            {
                value = new ValueView(value.ToInProcess().GetElementAt(index));
            }
        }

        return value.ToInProcess();
    }

    // Only small blobs can be tags or builtin names. An invalid list can contain
    // arbitrary data, including unevaluated template children.
    internal PineValue.BlobValue? NameBlob()
    {
        if (Concrete is { } concrete)
            return concrete as PineValue.BlobValue;

        if (!_inProcess!.IsBlob() || _inProcess.GetLength() > InternalExpression.ExpressionValueEncoding.MaxNameBytes)
            return null;

        return _inProcess.EvaluateIfBlob();
    }
}
