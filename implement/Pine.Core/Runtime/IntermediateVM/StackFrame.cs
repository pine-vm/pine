using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;

namespace Pine.Core.Runtime.IntermediateVM;


/// <summary>
/// Represents an active stack frame in the Pine intermediate VM.
/// Each frame holds the compiled instructions, input arguments, indexed slots and profiling counters.
/// </summary>
public record StackFrame
{
    private Expression? _canonicalExpression;

    private ExpressionIdentity? _identity;

    /// <summary>Already available compact callee encoding, when supplied by execution.</summary>
    public PineValue? ExpressionValue { get; init; }

    /// <summary>Public canonical view, materialized only for consumers that request it.</summary>
    public Expression Expression
    {
        get => _canonicalExpression ??= Identity.CanonicalExpression;
        init { _canonicalExpression = value; _identity = null; }
    }

    /// <summary>Runtime identity with demand-driven canonical views.</summary>
    public ExpressionIdentity Identity =>
        _identity ??=
            new(
                Runtime.InternalExpression.ExpressionConversion.FromCanonicalCached(_canonicalExpression!),
                ExpressionValue);

    internal InternalExpression.Expression InternalExpression =>
        Identity.InternalExpression;

    /// <summary>Compiled frame instructions, absent for stepwise frames.</summary>
    public StackFrameInstructions? Instructions { get; init; }

    /// <summary>Frame arguments, absent for synthetic continuations.</summary>
    public StackFrameInput? InputValues { get; init; }

    private sealed record ExternalStorage(Memory<PineValueInProcess?> Stack, Memory<PineValueInProcess> Locals);

    // Only callers of the public constructor can supply disjoint regions.
    private readonly ExternalStorage? _external;

    /// <summary>Compatibility view of temporary slots.</summary>
    public Memory<PineValueInProcess?> StackValues
    {
        get => _external?.Stack ?? new Memory<PineValueInProcess?>(Slots)[(Instructions?.LocalSlotCount ?? 0)..];
        init => _external = new(value, LocalsValues);
    }

    /// <summary>Local variable storage.</summary>
    public Memory<PineValueInProcess> LocalsValues
    {
        get => _external?.Locals ?? Slots.AsMemory(0, Instructions?.LocalSlotCount ?? 0);
        init => _external = new(StackValues, value);
    }

    internal PineValueInProcess[] Slots { get; } = [];

    internal PineValueInProcess Read(int index) =>
        Slots[index] ?? throw new InvalidOperationException($"Uninitialized frame slot {index}.");

    internal void WriteResult(int destination, PineValueInProcess value)
    {
        Slots[destination] = value;
        ++InstructionPointer;
    }

    internal void CompleteCall(PineValueInProcess value)
    {
        if (Specialization is not null)
            Specialization.ReturningFromChildFrame(value);

        else
            WriteResult(Instructions!.Code[InstructionPointer].Destination, value);
    }

    /// <summary>Counters at entry.</summary>
    public StackFrameProfilingBaseline ProfilingBaseline { get; init; }

    /// <summary>Optional stepwise specialization.</summary>
    public ApplyStepwise? Specialization { get; init; }

    /// <summary>Creates a frame from the public canonical expression representation.</summary>
    public StackFrame(
        PineValue? expressionValue,
        Expression expression,
        StackFrameInstructions instructions,
        StackFrameInput inputValues,
        Memory<PineValueInProcess?> stackValues,
        Memory<PineValueInProcess> localsValues,
        StackFrameProfilingBaseline profilingBaseline,
        ApplyStepwise? specialization)
    {
        ExpressionValue = expressionValue;
        _canonicalExpression = expression;
        Instructions = instructions;
        InputValues = inputValues;
        _external = new(stackValues, localsValues);
        ProfilingBaseline = profilingBaseline;
        Specialization = specialization;
    }

    internal StackFrame(
        PineValue? expressionValue,
        ExpressionIdentity identity,
        StackFrameInstructions? instructions,
        StackFrameInput? inputValues,
        PineValueInProcess[] slots,
        StackFrameProfilingBaseline profilingBaseline,
        ApplyStepwise? specialization)
    {
        ExpressionValue = expressionValue;
        _identity = identity;

        Instructions = instructions;
        InputValues = inputValues;
        Slots = slots;
        ProfilingBaseline = profilingBaseline;
        Specialization = specialization;
    }

    /// <summary>Deconstructs the public canonical frame contract.</summary>
    public void Deconstruct(
        out PineValue? expressionValue,
        out Expression expression,
        out StackFrameInstructions? instructions,
        out StackFrameInput? inputValues,
        out Memory<PineValueInProcess?> stackValues,
        out Memory<PineValueInProcess> localsValues,
        out StackFrameProfilingBaseline profilingBaseline,
        out ApplyStepwise? specialization)
    {
        expressionValue = ExpressionValue;
        expression = Expression;
        instructions = Instructions;
        inputValues = InputValues;
        stackValues = StackValues;
        localsValues = LocalsValues;
        profilingBaseline = ProfilingBaseline;
        specialization = Specialization;
    }

    /// <inheritdoc/>
    public virtual bool Equals(StackFrame? other) =>
        other is not null && EqualityContract == other.EqualityContract &&
        Equals(Expression, other.Expression) && Equals(ExpressionValue, other.ExpressionValue) &&
        Equals(Instructions, other.Instructions) && Equals(InputValues, other.InputValues) &&
        StackValues.Equals(other.StackValues) && LocalsValues.Equals(other.LocalsValues) &&
        ProfilingBaseline.Equals(other.ProfilingBaseline) && Equals(Specialization, other.Specialization) &&
        FrameIndex == other.FrameIndex && InstructionPointer == other.InstructionPointer &&
        StackPointer == other.StackPointer && LoopIterationCount == other.LoopIterationCount &&
        InstructionCount == other.InstructionCount;

    /// <inheritdoc/>
    public override int GetHashCode()
    {
        var hash = new HashCode();
        hash.Add(EqualityContract);
        hash.Add(Expression);
        hash.Add(ExpressionValue);
        hash.Add(Instructions);
        hash.Add(InputValues);
        hash.Add(StackValues);
        hash.Add(LocalsValues);
        hash.Add(ProfilingBaseline);
        hash.Add(Specialization);
        hash.Add(FrameIndex);
        hash.Add(InstructionPointer);
        hash.Add(StackPointer);
        hash.Add(LoopIterationCount);
        hash.Add(InstructionCount);
        return hash.ToHashCode();
    }

    /// <summary>
    /// Unique index assigned when this frame is pushed during an evaluation.
    /// </summary>
    public long FrameIndex { get; set; }

    /// <summary>
    /// The index of the next instruction to execute within <see cref="StackFrameInstructions.Instructions"/>.
    /// </summary>
    public int InstructionPointer { get; set; } = 0;

    /// <summary>
    /// The index of the next free slot on the evaluation stack, also representing the current stack depth.
    /// </summary>
    public int StackPointer { get; set; } = 0;

    /// <summary>
    /// The number of backward jumps (loop iterations) executed in this frame.
    /// </summary>
    public long LoopIterationCount { get; set; } = 0;

    /// <summary>
    /// The total number of instructions executed in this frame.
    /// </summary>
    public long InstructionCount { get; set; } = 0;

    /// <summary>
    /// Handles the return value from a child stack frame.
    /// If this frame uses a stepwise <see cref="Specialization"/>, the return value is forwarded to
    /// the specialization's continuation callback; otherwise, it is pushed onto the evaluation stack.
    /// </summary>
    public void ReturnFromChildFrame(PineValueInProcess frameReturnValue)
    {
        if (Specialization is not null)
        {
            Specialization.ReturningFromChildFrame(frameReturnValue);
            return;
        }

        PushInstructionResult(frameReturnValue);
    }

    /// <summary>
    /// Pushes a value onto the evaluation stack and advances the instruction pointer to the next instruction.
    /// </summary>
    public void PushInstructionResult(PineValueInProcess value)
    {
        if (value is null)
        {
            throw new InvalidOperationException(
                "PushInstructionResult called with null value");
        }

        if (StackPointer < 0)
            throw new InvalidOperationException("PushInstructionResult called with negative stack pointer");

        if (StackPointer >= StackValues.Length)
        {
            throw new InvalidOperationException(
                $"Stack overflow: Attempting to push value onto stack at position {StackPointer}, " +
                $"but stack size is only {StackValues.Length}");
        }

        StackValues.Span[StackPointer] = value;
        StackPointer++;
        ++InstructionPointer;
    }

    /// <summary>
    /// Stores a value in the local variable slot at the given index.
    /// </summary>
    public void LocalSet(int localIndex, PineValueInProcess value)
    {
        if (value is null)
        {
            throw new InvalidOperationException(
                "LocalSet called with null value");
        }

        LocalsValues.Span[localIndex] = value;
    }

    /// <summary>
    /// Retrieves the value from the local variable slot at the given index.
    /// </summary>
    public PineValueInProcess LocalGet(int localIndex)
    {
        var value = LocalsValues.Span[localIndex];

        if (value is null)
        {
            throw new InvalidOperationException(
                "LocalGet called with null value");
        }

        return value;
    }

    /// <summary>
    /// Pops and returns the topmost value from the evaluation stack,
    /// clearing the slot and decrementing the stack pointer.
    /// </summary>
    public PineValueInProcess PopTopmostFromStack()
    {
        if (StackPointer <= 0)
            throw new InvalidOperationException("ConsumeSingleFromStack called with empty stack");

        --StackPointer;

        var itemValue =
            StackValues.Span[StackPointer]
            ??
            throw new InvalidOperationException("Invalid program code: null reference on pop from stack");

        StackValues.Span[StackPointer] = null;

        return itemValue;
    }

    /// <summary>
    /// Returns the topmost value from the evaluation stack without removing it.
    /// </summary>
    public PineValueInProcess PeekTopmostFromStack()
    {
        if (StackPointer <= 0)
            throw new InvalidOperationException("PeekTopmostFromStack called with empty stack");

        var itemValue =
            StackValues.Span[StackPointer - 1]
            ??
            throw new InvalidOperationException("Invalid program code: null reference on pop from stack");

        return itemValue;
    }

    /// <summary>
    /// Returns a value at the given depth from the top of the evaluation stack without removing it.
    /// </summary>
    public PineValueInProcess PeekFromStack(int depth)
    {
        var stackIndex = StackPointer - depth - 1;

        if (stackIndex < 0)
            throw new InvalidOperationException("PeekFromStack called beyond stack depth");

        return
            StackValues.Span[stackIndex]
            ??
            throw new InvalidOperationException("Invalid program code: null reference on peek from stack");
    }

    /// <summary>
    /// Drops the given number of values from the top of the evaluation stack.
    /// </summary>
    public void PopFromStack(int count)
    {
        if (count < 0 || count > StackPointer)
            throw new InvalidOperationException("PopFromStack called with invalid count");

        StackValues.Span.Slice(StackPointer - count, count).Clear();
        StackPointer -= count;
    }
}

/// <summary>
/// Records the profiling counter values at the time a stack frame is created,
/// used to compute per-frame deltas for instruction count, invocation count, and other metrics.
/// </summary>
public record struct StackFrameProfilingBaseline(
    EvalWorkCountersByOrigin BeginCountersByOrigin,
    long BeginEvalCount,
    long BeginStackFrameCount)
{
    // Three full counter sets are needed only for per-application reporting.
    // Ordinary cache admission only reads the instruction and frame counts.
    private sealed record Snapshot(EvalWorkCountersByOrigin Counters);

    private Snapshot? _snapshot = BeginCountersByOrigin == default ? null : new(BeginCountersByOrigin);

    internal long BeginInstructionCount { get; private set; } = BeginCountersByOrigin.VirtualMachine.InstructionCount;

    /// <summary>Counter origins at frame entry for function-application reports.</summary>
    public EvalWorkCountersByOrigin BeginCountersByOrigin
    {
        readonly get => _snapshot?.Counters ??
            new EvalWorkCountersByOrigin(default(EvalWorkCounters) with { InstructionCount = BeginInstructionCount }, default, default);
        set
        {
            _snapshot = value == default ? null : new(value);
            BeginInstructionCount = value.VirtualMachine.InstructionCount;
        }
    }

    internal static StackFrameProfilingBaseline ForAdmission(long instructionCount, long stackFrameCount) =>
        new() { BeginInstructionCount = instructionCount, BeginStackFrameCount = stackFrameCount };
}


/*
 * TODO: Expand the stack frame instruction format so that we can model these specializations
 * as precompiled stack frames.
 * That means the stack frame (instruction) model needs to be able to loop (mutate counter in place) and to supply inputs.
 * */

/// <summary>
/// Manages the VM's stepwise execution of fused application chains.
/// Each step requests evaluation of a known expression or an encoded expression value,
/// or signals completion.
/// </summary>
public record ApplyStepwise
{
    /// <summary>
    /// The current step result, indicating whether to continue with another sub-expression evaluation
    /// or that the computation has completed.
    /// </summary>
    public StepResult CurrentStep { private set; get; }

    /// <summary>
    /// Initializes a new <see cref="ApplyStepwise"/> with the given initial continuation step.
    /// </summary>
    public ApplyStepwise(StepResult.Continue start)
    {
        CurrentStep = start;
    }

    /// <summary>
    /// Initializes a new <see cref="ApplyStepwise"/> with an encoded-expression continuation step.
    /// </summary>
    public ApplyStepwise(StepResult.ContinueEval start)
    {
        CurrentStep = start;
    }

    /// <summary>
    /// Feeds the return value from a child stack frame into the current continuation callback,
    /// advancing to the next step.
    /// </summary>
    public void ReturningFromChildFrame(PineValueInProcess frameReturnValue)
    {
        if (CurrentStep is StepResult.Continue cont)
        {
            CurrentStep = cont.Callback(frameReturnValue);
        }
        else if (CurrentStep is StepResult.ContinueEval continueEval)
        {
            CurrentStep = continueEval.Callback(frameReturnValue);
        }
        else
        {
            throw new Exception("Returning on frame already completed earlier.");
        }
    }

    /// <summary>
    /// Represents the result of a single step in a stepwise computation.
    /// </summary>
    public abstract record StepResult
    {
        /// <summary>
        /// Indicates that the computation needs to evaluate the given expression in the given environment,
        /// and then pass the result to the callback to produce the next step.
        /// </summary>
        public sealed record Continue(
            ExpressionIdentity Identity,
            PineValueInProcess EnvironmentValue,
            Func<PineValueInProcess, StepResult> Callback,
            bool CountInvocation = true,
            PineValue? ExpressionValue = null,
            StackFrameInput? ProjectedInput = null,
            StackFrameInstructions? ProjectedInstructions = null,
            Func<PrecompiledResult>? SelectedPrecompiled = null,
            bool PrecompiledSelectionAttempted = false)
            : StepResult
        {
            /// <summary>Materializes continuation syntax only when a consumer explicitly requests it.</summary>
            public Expression Expression => Identity.CanonicalExpression;
        }

        /// <summary>
        /// Indicates that the computation needs to parse and evaluate an encoded expression value.
        /// </summary>
        public sealed record ContinueEval(
            PineValueInProcess ExpressionValue,
            PineValueInProcess EnvironmentValue,
            Func<PineValueInProcess, StepResult> Callback,
            bool CountInvocation = true)
            : StepResult;

        /// <summary>
        /// Indicates that the stepwise computation has finished and produced the given final value.
        /// </summary>
        public sealed record Complete(PineValueInProcess PineValue)
            : StepResult;
    }
}
