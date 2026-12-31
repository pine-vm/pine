using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// A borrowed return-slot view, valid until the invocation's stack storage is reused.
/// Consumers retaining it must copy the slots or materialize the canonical value.
/// </summary>
public readonly struct InvocationResult
{
    private readonly PineValueInProcess? _canonical;

    private readonly ReadOnlyMemory<PineValueInProcess?> _slots;

    /// <summary>The statically established canonical reconstruction recipe.</summary>
    public ReturnValueLayout Layout { get; }

    /// <summary>Creates a borrowed view of flattened return components.</summary>
    public InvocationResult(ReturnValueLayout layout, ReadOnlyMemory<PineValueInProcess?> slots)
    {
        if (slots.Length != layout.SlotCount)
            throw new ArgumentException("Return slot count does not match the layout.", nameof(slots));

        Layout = layout;
        _slots = slots;
    }

    /// <summary>Creates an ordinary canonical result.</summary>
    public InvocationResult(PineValueInProcess value)
    {
        _canonical = value;
        Layout = ReturnValueLayout.Canonical;
    }

    /// <summary>Obtains a component without reconstructing the canonical value.</summary>
    public PineValueInProcess Component(int index) =>
        _canonical is not null && index == 0
        ?
        _canonical
        :
        _slots.Span[index] ?? throw new InvalidOperationException("Missing return component.");

    /// <summary>Constructs the canonical result only when requested.</summary>
    public PineValueInProcess Materialize() => _canonical ?? Layout.Materialize(_slots.Span);

    internal bool MayContainDeferred
    {
        get
        {
            if (_canonical is not null)
                return _canonical.MayContainDeferred;

            foreach (var slot in _slots.Span)
                if (slot?.MayContainDeferred is true)
                    return true;

            return false;
        }
    }

    internal PineValueInProcess Project(ReadOnlySpan<int> path) =>
        _canonical is null
        ?
        Layout.Project(_slots.Span, path)
        :
        PineValueInProcess.ValueInProcessFromPathOrNull(_canonical, path) ?? PineValueInProcess.EmptyList;

    internal bool IsActive(ReturnValueLayout.Slot slot)
    {
        foreach (var guard in slot.Guards)
        {
            if (!PineValueInProcess.AreEqual(Project(guard.Path.AsSpan()), guard.Value))
                return false;
        }

        return true;
    }

    internal void CopyTo(ReturnValueLayout layout, Span<PineValueInProcess?> destination)
    {
        if (_canonical is null && Layout.Equals(layout))
            _slots.Span.CopyTo(destination);

        else
            layout.Deconstruct(this, destination);
    }

    /// <summary>Adapts an ordinary result to the return-consumer contract.</summary>
    public static implicit operator InvocationResult(PineValueInProcess value) => new(value);

    internal CachedInvocationResult Snapshot()
    {
        if (Layout.Recipe is not (ReturnValueLayout.Node.List or ReturnValueLayout.Node.Variant))
            return new(Materialize().Evaluate());

        // Never publish a slice of the caller's slot bank or a lazy value that
        // might retain its environment. Freeze just the returned components.
        var slots = new PineValueInProcess?[Layout.SlotCount];

        for (var i = 0; i < slots.Length; ++i)
        {
            slots[i] =
                IsActive(Layout.Slots[i])
                ?
                PineValueInProcess.Create(Component(i).Evaluate())
                :
                PineValueInProcess.EmptyList;
        }

        return new(Layout, slots);
    }
}

internal readonly struct CachedInvocationResult
{
    private readonly PineValue? _value;

    private readonly ReturnValueLayout? _layout;

    private readonly PineValueInProcess?[]? _slots;

    public CachedInvocationResult(PineValue value) => _value = value;

    public CachedInvocationResult(ReturnValueLayout layout, PineValueInProcess?[] slots) =>
        (_layout, _slots) = (layout, slots);

    public InvocationResult AsResult() =>
        _value is not null ? new(PineValueInProcess.Create(_value)) : new(_layout!, _slots!);

    public PineValue Materialize() => _value ?? AsResult().Materialize().Evaluate();
}
