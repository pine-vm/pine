using Pine.Core.Addressing;
using Pine.Core.CLI;
using Pine.Core.CodeAnalysis;
using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.Internal;
using Pine.Core.PineLanguage;
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Globalization;
using System.Linq;
using System.Numerics;

namespace Pine.Core.Runtime.IntermediateVM;

/*
 * As in the Pine language, the value representing True for conditional jumps is (Blob [4]).
 * 
 * As in the Pine language, operations expecting integers will return an empty list if one
 * of the operand values is not a valid encoding of an integer.
 * */

/// <summary>
/// Operation vocabulary. Stack effects describe compiler fragments only. Executable
/// instructions identify their ordered sources and destinations explicitly.
/// </summary>
public enum StackInstructionKind
{
    /// <summary>
    /// Push the literal from <see cref="StackInstruction.Literal"/> to the stack.
    /// </summary>
    Push_Literal,

    /// <summary>
    /// Copy the topmost stack values into <see cref="StackInstruction.LocalIndices"/> in order,
    /// then pop <see cref="StackInstruction.PopCount"/> stack values.
    /// </summary>
    Local_Set,

    /// <summary>
    /// Load the locals at <see cref="StackInstruction.LocalIndices"/> in order and push them to the stack.
    /// </summary>
    Local_Get,

    /// <summary>
    /// Get the element at <see cref="StackInstruction.SkipCount"/> from each local in
    /// <see cref="StackInstruction.LocalIndices"/> and push the elements to the stack.
    /// </summary>
    Local_Get_Skip_Head_Const,

    /// <summary>
    /// Drop <see cref="StackInstruction.PopCount"/> values from the top of the stack.
    /// </summary>
    Pop,

    /// <summary>
    /// Gets the length of the input as integer.
    /// <para />
    /// This corresponds to the built-in function 'length' of the Pine language.
    /// </summary>
    Length,

    /// <summary>
    /// Gets the length of the input as integer and
    /// checks if it is equal to the constant from <see cref="StackInstruction.IntegerLiteral"/>.
    /// </summary>
    Length_Equal_Const,

    /// <summary>
    /// Concatenates the items in the list from the input.
    /// </summary>
    Concat_Generic,

    /// <summary>
    /// Concatenate input 0 and input 1. For mismatched types, return input 1.
    /// </summary>
    Concat_Binary,

    /// <summary>
    /// Prepend the first TakeCount inputs, in order, to the last input list.
    /// </summary>
    Prepend_List_Items,

    /// <summary>
    /// Append the next TakeCount inputs, in order, to input 0.
    /// </summary>
    Append_List_Items,

    /// <summary>
    /// Slice input 0 at the offset in input 1 for the length in input 2.
    /// </summary>
    Slice_Skip_Var_Take_Var,

    /// <summary>
    /// Slice input 0 at the offset in input 1 for TakeCount elements.
    /// </summary>
    Slice_Skip_Var_Take_Const,

    /// <summary>
    /// Apply the generic Pine skip function to the input.
    /// </summary>
    Skip_Generic,

    /// <summary>
    /// Skip the number of elements in input 1 from input 0. An invalid count yields an empty list.
    /// </summary>
    Skip_Binary,

    /// <summary>
    /// Skips a constant number of elements from the input,
    /// using the count from <see cref="StackInstruction.SkipCount"/>.
    /// </summary>
    Skip_Const,

    /// <summary>
    /// Apply the generic Pine take function to the input.
    /// </summary>
    Take_Generic,

    /// <summary>
    /// Take the number of elements in input 1 from input 0. An invalid count yields an empty list.
    /// </summary>
    Take_Binary,

    /// <summary>
    /// Takes a constant number of elements from the beginning of the input,
    /// using the count from <see cref="StackInstruction.TakeCount"/>.
    /// </summary>
    Take_Const,

    /// <summary>
    /// Takes a constant number of elements from the end of the input,
    /// using the count from <see cref="StackInstruction.TakeCount"/>.
    /// </summary>
    Take_Last_Const,

    /// <summary>
    /// Read the element of input 0 at the index in input 1.
    /// </summary>
    Skip_Head_Binary,

    /// <summary>
    /// From the input, get the element at the index of <see cref="StackInstruction.SkipCount"/>.
    /// </summary>
    Skip_Head_Const,

    /// <summary>
    /// Read the first element of the input.
    /// </summary>
    Head_Generic,

    /// <summary>
    /// Reverse the input sequence.
    /// </summary>
    Reverse,

    /// <summary>
    /// Build a list from the ordered inputs.
    /// </summary>
    Build_List,

    /// <summary>
    /// Build a list from the literal prefix followed by the ordered inputs.
    /// </summary>
    Build_List_With_Prefix,

    /// <summary>
    /// Check if both inputs are equal.
    /// </summary>
    Equal_Binary,

    /// <summary>
    /// Checks if both inputs are not equal. Returns the negated boolean result.
    /// </summary>
    Not_Equal_Binary,

    /// <summary>
    /// Checks if the input is equal to the literal from <see cref="StackInstruction.Literal"/>.
    /// </summary>
    Equal_Binary_Const,

    /// <summary>
    /// Checks if the input is not equal to the literal from <see cref="StackInstruction.Literal"/>.
    /// Returns the negated boolean result.
    /// </summary>
    Not_Equal_Binary_Const,

    /// <summary>
    /// Check if all items in the list from the input are equal.
    /// </summary>
    Equal_Generic,

    /// <summary>
    /// An application of <see cref="BuiltinFunction.equal(PineValue)"/> which checks if the input is a list.
    /// One way compilers form such a test is to <see cref="BuiltinFunction.take(PineValue)"/> zero items from the value and
    /// then compare that to an empty list.
    /// </summary>
    Is_List_Value,

    /// <summary>
    /// An application of <see cref="BuiltinFunction.equal(PineValue)"/> which checks if the input is a blob.
    /// One way compilers form such a test is to <see cref="BuiltinFunction.take(PineValue)"/> zero items from the value and
    /// then compare that to an empty blob.
    /// </summary>
    Is_Blob_Value,

    /// <summary>
    /// Negate the input, works for both integers and booleans.
    /// </summary>
    Negate,

    /// <summary>
    /// Corresponding to the built-in function 'int_is_sorted_asc' of the Pine language,
    /// when the compiler cannot prove a more specific representation.
    /// </summary>
    Int_Is_Sorted_Asc_Generic,

    /// <summary>
    /// Test whether input 0 is less than input 1. Invalid integers yield an empty list.
    /// </summary>
    Int_Less_Than_Binary,

    /// <summary>
    /// Test whether input 0 is at most input 1. Invalid integers yield an empty list.
    /// </summary>
    Int_Less_Than_Or_Equal_Binary,

    /// <summary>
    /// Reads the input as an integer and checks if it is less than the constant
    /// from <see cref="StackInstruction.IntegerLiteral"/>.
    /// Returns a boolean result. If the value is not a valid integer, returns an empty list.
    /// </summary>
    Int_Less_Than_Const,

    /// <summary>
    /// Reads the input as an integer and checks if it is less than or equal to the constant
    /// from <see cref="StackInstruction.IntegerLiteral"/>.
    /// Returns a boolean result. If the value is not a valid integer, returns an empty list.
    /// </summary>
    Int_Less_Than_Or_Equal_Const,

    /// <summary>
    /// Reads the input as an integer and checks if it is greater than or equal to the constant
    /// from <see cref="StackInstruction.IntegerLiteral"/>.
    /// Returns a boolean result. If the value is not a valid integer, returns an empty list.
    /// </summary>
    Int_Greater_Than_Or_Equal_Const,

    /// <summary>
    /// Interprets the input as an unsigned integer and checks if it is less than or equal to
    /// the constant from <see cref="StackInstruction.IntegerLiteral"/>.
    /// Returns a boolean result. If conversion fails, returns an empty list.
    /// </summary>
    Int_Unsigned_Less_Than_Or_Equal_Const,

    /// <summary>
    /// Interprets the input as an unsigned integer and checks if it is greater than or equal to
    /// the constant from <see cref="StackInstruction.IntegerLiteral"/>.
    /// Returns a boolean result. If conversion fails, returns an empty list.
    /// </summary>
    Int_Unsigned_Greater_Than_Or_Equal_Const,

    /// <summary>
    /// Jump to the offset from <see cref="StackInstruction.JumpOffset"/> if the input
    /// is equal to the value from <see cref="StackInstruction.Literal"/>.
    /// </summary>
    Jump_If_Equal_Const,

    /// <summary>
    /// Jump by JumpOffset when the input length equals IntegerLiteral.
    /// </summary>
    Jump_If_Length_Equal_Const,

    /// <summary>
    /// Unconditional jump to the offset from <see cref="StackInstruction.JumpOffset"/>.
    /// </summary>
    Jump_Const,

    /// <summary>
    /// Return the indicated contiguous range of slots using the frame return layout.
    /// </summary>
    Return,

    /// <summary>
    /// Parse input 1 as an expression and evaluate it in the environment in input 0.
    /// </summary>
    Eval_Binary,

    /// <summary>
    /// Evaluate the final input in each of the preceding TakeCount environments, innermost first.
    /// </summary>
    Eval_Multi,

    /// <summary>
    /// Call the specified frame with the ordered inputs. Results occupy contiguous output slots.
    /// </summary>
    Invoke_StackFrame_Const,

    /// <summary>
    /// Add both inputs.
    /// </summary>
    Int_Add_Binary,

    /// <summary>
    /// Add the integer literal from <see cref="StackInstruction.IntegerLiteral"/>.
    /// </summary>
    Int_Add_Const,

    /// <summary>
    /// Interpret the input as unsigned integer and add the integer literal from <see cref="StackInstruction.IntegerLiteral"/>.
    /// </summary>
    Int_Unsigned_Add_Const,

    /// <summary>
    /// Add all items in the list from the input.
    /// </summary>
    Int_Add_Generic,

    /// <summary>
    /// Compute input 0 plus input 1 times IntegerLiteral.
    /// </summary>
    Int_Mul_Const_Add_Binary,

    /// <summary>
    /// Multiply both inputs.
    /// </summary>
    Int_Mul_Binary,

    /// <summary>
    /// Multiply the input with the integer literal from <see cref="StackInstruction.IntegerLiteral"/>.
    /// </summary>
    Int_Mul_Const,

    /// <summary>
    /// Multiply all items in the list from the input.
    /// </summary>
    Int_Mul_Generic,

    /// <summary>
    /// Bitwise AND all items in the list from the input.
    /// Not yet implemented in the VM; will throw at runtime.
    /// </summary>
    Bit_And_Generic,

    /// <summary>
    /// Computes the inputs' bitwise AND.
    /// </summary>
    Bit_And_Binary,

    /// <summary>
    /// Computes the input's bitwise AND
    /// with the constant from <see cref="StackInstruction.Literal"/>.
    /// </summary>
    Bit_And_Const,

    /// <summary>
    /// Bitwise OR all items in the list from the input.
    /// Not yet implemented in the VM; will throw at runtime.
    /// </summary>
    Bit_Or_Generic,

    /// <summary>
    /// Computes the inputs' bitwise OR.
    /// </summary>
    Bit_Or_Binary,

    /// <summary>
    /// Computes the input's bitwise OR
    /// with the constant from <see cref="StackInstruction.Literal"/>.
    /// </summary>
    Bit_Or_Const,

    /// <summary>
    /// Bitwise XOR all items in the list from the input.
    /// Not yet implemented in the VM; will throw at runtime.
    /// </summary>
    Bit_Xor_Generic,

    /// <summary>
    /// Computes the inputs' bitwise XOR.
    /// </summary>
    Bit_Xor_Binary,

    /// <summary>
    /// Computes the input's bitwise NOT.
    /// </summary>
    Bit_Not,

    /// <summary>
    /// Shift input 0 left by input 1. An invalid count yields an empty list.
    /// </summary>
    Bit_Shift_Left_Binary,

    /// <summary>
    /// Shifts the input left by the constant
    /// from <see cref="StackInstruction.ShiftCount"/>.
    /// </summary>
    Bit_Shift_Left_Const,

    /// <summary>
    /// Shift left all items in the list from the input.
    /// Not yet implemented in the VM; will throw at runtime.
    /// </summary>
    Bit_Shift_Left_Generic,

    /// <summary>
    /// Shift input 0 right by input 1. An invalid count yields an empty list.
    /// </summary>
    Bit_Shift_Right_Binary,

    /// <summary>
    /// Shifts the input right by the constant
    /// from <see cref="StackInstruction.ShiftCount"/>.
    /// </summary>
    Bit_Shift_Right_Const,

    /// <summary>
    /// Shift right all items in the list from the input.
    /// Not yet implemented in the VM; will throw at runtime.
    /// </summary>
    Bit_Shift_Right_Generic,

    /// <summary>
    /// Return true only when both inputs are true.
    /// </summary>
    Logical_And_Binary,

    /// <summary>
    /// Trim leading zero bytes from the input, keeping at least TakeCount bytes.
    /// </summary>
    Blob_Trim_Leading_Zeros,

    /// <summary>
    /// Test whether the slice of input 0 at the offset in input 1 matches Literal.
    /// </summary>
    Slice_Skip_Var_Equal_Const,

    /// <summary>
    /// Branch by the offset in SwitchJumpTable for the input, or fall through.
    /// </summary>
    Switch_Jump_If_Equal_Const,

    /// <summary>
    /// Match SliceSwitchCases in order against input 0 at the offset given by input 1 times IntegerLiteral.
    /// </summary>
    Switch_Jump_If_Slice_Skip_Var_Equal_Const,

    /// <summary>
    /// Store <see cref="StackInstruction.Literal"/> directly in the single <see cref="StackInstruction.LocalIndices"/> index
    /// without changing the evaluation stack.
    /// </summary>
    Local_Set_Literal,

    /// <summary>
    /// Evaluate the expression encoded by Literal in the input environment.
    /// </summary>
    Eval_Const,

    /// <summary>
    /// Add <see cref="StackInstruction.IntegerLiteral"/> to the integer in
    /// each of <see cref="StackInstruction.LocalIndices"/> and store the results in those locals.
    /// Leaves the evaluation stack unchanged.
    /// </summary>
    Local_Int_Add_Const,

    /// <summary>
    /// Look up the input in ValueMap. On a miss, write Literal or jump without defining the output.
    /// </summary>
    Select_Value_Const,

    /// <summary>
    /// Marks entry to a branch containing malformed syntax. The literal holds the original branch encoding.
    /// For a wholly malformed constant Eval target, consumes the callee environment instead of opening a frame.
    /// </summary>
    Report_Malformed_Branch,

    /// <summary>Write a sequence of independent literal values to the listed frame slots.</summary>
    Load_Literals,

    /// <summary>Load a constant into an assigned slot.</summary>
    Load_Literal,

    /// <summary>Execute an ordered schedule of source-to-destination transfers.</summary>
    Copy_Slots,

    /// <summary>Transfer one reference using only inline operands.</summary>
    Copy_Slot,

    /// <summary>Charge logical work at an otherwise empty block boundary.</summary>
    Account_Work,

    /// <summary>Release a contiguous range of dead references.</summary>
    Clear_Slots,

    /// <summary>Return input 1 if equal to input 0, otherwise retain input 0.</summary>
    Merge_Equal,

    /// <summary>
    /// Compare the optional literal prefix and TakeCount items to the last input
    /// before building a list. Reuse that input on equality.
    /// </summary>
    Build_List_Or_Reuse,

    /// <summary>Build a list in item order from a mixture of literal values and input slots.</summary>
    Build_List_With_Literals,

    /// <summary>Test a signed integer against two inclusive constant bounds.</summary>
    Int_In_Range_Const,

    /// <summary>Test an unsigned integer against two inclusive constant bounds.</summary>
    Int_Unsigned_In_Range_Const,

    /// <summary>Evaluate input 1 as Pine code once per item of input 0, with the item as its environment.</summary>
    List_Map,

    /// <summary>Test whether input 0 equals any item or single-byte blob in input 1.</summary>
    Equal_Any_Binary,

    /// <summary>Test whether input 0 equals any item in the literal list.</summary>
    Equal_Any_Const,

    /// <summary>
    /// Compare a window of input 0 against the literal list's keys, using each key's length.
    /// Input 1 supplies the skip count, scaled by the integer literal.
    /// </summary>
    Slice_Skip_Var_Equal_Any_Const,

    /// <summary>Keep the first occurrence of each distinct item in input 0, using Pine equality.</summary>
    List_Distinct_Equal,

    /// <summary>Replace an item in input 0 at the index in input 1 with input 2.</summary>
    List_Set_Index,

    /// <summary>Advance by the constant step from input 1 while a window of input 0 matches a literal key.</summary>
    Scan_Slice_While_Const,

    /// <summary>Advance by the constant step from input 1 until a window of input 0 matches a literal key.</summary>
    Scan_Slice_Until_Const,

    /// <summary>Finds one matching list item and writes results only on the jump edge.</summary>
    List_Find,

    /// <summary>Initializes a frame-local list cursor from the source slot.</summary>
    List_Cursor_Init,

    /// <summary>Yields the next item or jumps on exhaustion without writing any output slots.</summary>
    List_Cursor_Next,

    /// <summary>Writes the current list cursor index as a Pine integer.</summary>
    List_Cursor_Index,

    /// <summary>Loads a constant bit pattern into a word slot.</summary>
    Word_Load_Const,
    /// <summary>Converts a signed-magnitude Pine integer to a fixed-width two's-complement word.</summary>
    Word_From_Integer,
    /// <summary>Loads the low bytes of a big-endian blob, padding with zeros.</summary>
    Word_From_Blob,
    /// <summary>Interprets a word as a signed two's-complement Pine integer.</summary>
    Word_To_Integer_Signed,
    /// <summary>Interprets a word as an unsigned Pine integer.</summary>
    Word_To_Integer_Unsigned,
    /// <summary>Writes an exact-width big-endian Pine blob.</summary>
    Word_To_Blob,
    /// <summary>Computes fixed-width bitwise conjunction.</summary>
    Word_And,
    /// <summary>Computes fixed-width bitwise disjunction.</summary>
    Word_Or,
    /// <summary>Computes fixed-width bitwise exclusive disjunction.</summary>
    Word_Xor,
    /// <summary>Complements all bits within the word width.</summary>
    Word_Not,
    /// <summary>Shifts left, discarding overflow and zero-filling vacated bits.</summary>
    Word_Shift_Left,
    /// <summary>Shifts right and zero-fills vacated bits.</summary>
    Word_Shift_Right_Unsigned,
    /// <summary>Shifts right and fills vacated bits with the sign bit.</summary>
    Word_Shift_Right_Signed,

    /// <summary>List-only membership for the earlier template with an explicit list guard.</summary>
    Equal_Any_List_Binary,
    /// <summary>Scan while matching with the earlier template's explicit offset normalization.</summary>
    Scan_Slice_While_Clamped_Const,
    /// <summary>Scan until matching with the earlier template's explicit offset normalization.</summary>
    Scan_Slice_Until_Clamped_Const,
}

/// <summary>
/// Holds information to identify the call target for a direct invocation,
/// and after linking, also a reference to the target stack frame instructions.
/// 
/// <para>
/// In the future, we will probably expand this record with a description of the interface of the callee,
/// describing both argument layout as well as how a list of returned values is to be
/// mapped to compose the canonical single return value.
/// </para>
/// </summary>
public record DirectInvocation
{
    private Expression? _canonicalExpression;

    private InternalExpression.Expression? _internalExpression;

    /// <summary>Canonical API view, reconstructed only when requested.</summary>
    public Expression Expression
    {
        get => _canonicalExpression ??= Runtime.InternalExpression.ExpressionConversion.ToCanonicalCached(InternalExpression);
        init { _canonicalExpression = value; _internalExpression = null; }
    }

    /// <summary>The stable encoded callee identity.</summary>
    public PineValue ExpressionEncoded { get; init; }

    /// <summary>The argument layout of the target frame.</summary>
    public StaticFunctionInterface InvocationInterface { get; init; }

    /// <summary>The assumptions pinned by a statically specialized call.</summary>
    public PineValueClass? EnvironmentConstraint { get; init; }

    /// <summary>The statically established return representation.</summary>
    public ReturnValueLayout ReturnLayout { get; init; } = ReturnValueLayout.Canonical;

    internal Lazy<StackFrameInstructions>? StaticInstructions { get; init; }

    internal InternalExpression.Expression? PreparedExpression { get; init; }

    internal InternalExpression.Expression InternalExpression =>
        _internalExpression ??= Runtime.InternalExpression.ExpressionConversion.FromCanonicalCached(Expression);

    /// <summary>Creates an invocation from the public canonical model.</summary>
    public DirectInvocation(
        Expression Expression,
        PineValue ExpressionEncoded,
        StaticFunctionInterface InvocationInterface)
    {
        _canonicalExpression = Expression;
        this.ExpressionEncoded = ExpressionEncoded;
        this.InvocationInterface = InvocationInterface;
    }

    internal DirectInvocation(
        InternalExpression.Expression expression,
        PineValue expressionEncoded,
        StaticFunctionInterface invocationInterface)
    {
        _internalExpression = expression;
        ExpressionEncoded = expressionEncoded;
        InvocationInterface = invocationInterface;
    }

    /// <inheritdoc/>
    public virtual bool Equals(DirectInvocation? other) =>
        ReferenceEquals(this, other) ||
        other is not null && InternalExpression.Equals(other.InternalExpression) &&
        ExpressionEncoded.Equals(other.ExpressionEncoded) && InvocationInterface.Equals(other.InvocationInterface) &&
        Equals(EnvironmentConstraint, other.EnvironmentConstraint) &&
        ReturnLayout.Equals(other.ReturnLayout) &&
        ReferenceEquals(_linkedStackFrameInstructions, other._linkedStackFrameInstructions);

    /// <inheritdoc/>
    public override int GetHashCode() =>
        HashCode.Combine(
            InternalExpression,
            ExpressionEncoded,
            InvocationInterface,
            EnvironmentConstraint,
            ReturnLayout,
            _linkedStackFrameInstructions is null
            ?
            0
            :
            System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(_linkedStackFrameInstructions));

    /// <summary>Deconstructs the public canonical invocation contract.</summary>
    public void Deconstruct(
        out Expression Expression,
        out PineValue ExpressionEncoded,
        out StaticFunctionInterface InvocationInterface)
    {
        Expression = this.Expression;
        ExpressionEncoded = this.ExpressionEncoded;
        InvocationInterface = this.InvocationInterface;
    }

    StackFrameInstructions? _linkedStackFrameInstructions;

    /// <summary>
    /// The linked target stack-frame instructions, resolved after compile-time linking.
    /// </summary>
    public StackFrameInstructions? LinkedStackFrameInstructions =>
        _linkedStackFrameInstructions ?? StaticInstructions?.Value;

    /// <summary>
    /// Links the target stack-frame instructions for this direct invocation.
    /// </summary>
    public void SetLinkedStackFrameInstructions(
        StackFrameInstructions linkedStackFrameInstructions)
    {
        _linkedStackFrameInstructions = linkedStackFrameInstructions;
    }
}

/// <summary>
/// One ordered case in a slice-switch instruction.
/// Literals in a single instruction must be distinct.
/// </summary>
public readonly record struct SliceSwitchCase(
    PineValue Literal,
    int JumpOffset);

/// <summary>
/// Operation metadata used by compiler fragments and on-demand disassembly.
/// Executable instructions always specify their frame slots in <see cref="Slots"/>.
/// LocalIndices and PopCount are only used during compilation, never by the dispatcher.
/// </summary>
/// <param name="Kind">The enum value specifying which operation to perform.</param>
/// <param name="Literal">An optional literal value (used by push or parse instructions).</param>
/// <param name="LocalIndices">Ordered local indices for local reads and writes.</param>
/// <param name="PopCount">Number of stack entries to remove for Pop or after Local_Set.</param>
/// <param name="SkipCount">An optional skip count used in slice/skip operations.</param>
/// <param name="TakeCount">An optional take count used in slice/build/direct invocation operations.</param>
/// <param name="JumpOffset">An optional offset for conditional or unconditional jumps.</param>
/// <param name="ShiftCount">An optional amount to shift bits, used by bitwise shift instructions.</param>
/// <param name="IntegerLiteral">An optional integer constant used by comparison and arithmetic instructions
/// such as <see cref="StackInstructionKind.Length_Equal_Const"/>,
/// <see cref="StackInstructionKind.Int_Add_Const"/>,
/// <see cref="StackInstructionKind.Int_Mul_Const"/>, and
/// <see cref="StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const"/>.</param>
/// <param name="OptimizedInvocation">
/// An optional <see cref="DirectInvocation"/> describing a direct stack-frame invocation target.
/// </param>
/// <param name="SwitchJumpTable">
/// Table of jump offsets for equality, see <see cref="StackInstructionKind.Switch_Jump_If_Equal_Const"/>
/// </param>
/// <param name="SliceSwitchCases">
/// Ordered cases for predicate-based slice matching, see
/// <see cref="StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const"/>.
/// </param>
/// <param name="ValueMap">Constant key/value mapping for <see cref="StackInstructionKind.Select_Value_Const"/>.</param>
public record StackInstruction(
    StackInstructionKind Kind,
    PineValueInProcess? Literal = null,
    BigInteger? IntegerLiteral = null,
    int? SkipCount = null,
    int? TakeCount = null,
    int? JumpOffset = null,
    int? ShiftCount = null,
    DirectInvocation? OptimizedInvocation = null,
    ImmutableDictionary<PineValue, int>? SwitchJumpTable = null,
    ImmutableArray<SliceSwitchCase> SliceSwitchCases = default,
    ImmutableArray<int> LocalIndices = default,
    int? PopCount = null,
    ImmutableDictionary<PineValue, PineValue>? ValueMap = null)
{
    /// <summary>Ordered frame slots and accounting for one executable operation.</summary>
    public sealed record Addressing(
        ImmutableArray<int> Inputs,
        ImmutableArray<int> Outputs,
        int Work = 1,
        int Builds = 0)
    {
        /// <inheritdoc/>
        public bool Equals(Addressing? other) =>
            other is not null && Work == other.Work && Builds == other.Builds &&
            Inputs.AsSpan().SequenceEqual(other.Inputs.AsSpan()) &&
            Outputs.AsSpan().SequenceEqual(other.Outputs.AsSpan());

        /// <inheritdoc/>
        public override int GetHashCode()
        {
            var hash = new HashCode();
            hash.Add(Work);
            hash.Add(Builds);

            foreach (var input in Inputs.AsSpan())
                hash.Add(input);

            foreach (var output in Outputs.AsSpan())
                hash.Add(output);

            return hash.ToHashCode();
        }
    }

    /// <summary>Always present on disassembled executable instructions; absent on compiler fragments.</summary>
    public Addressing? Slots { get; init; }

    /// <summary>
    /// Positions supplied by the list in <see cref="Literal"/> for
    /// <see cref="StackInstructionKind.Build_List_With_Literals"/>. Other items use slots in input order.
    /// </summary>
    public ImmutableArray<int> LiteralItemIndices { get; init; }

    /// <summary>Predicate environment is [item, capture0, ...]; captures follow the source slot.</summary>
    public sealed record ListFindOptions(Expression Predicate, int CaptureCount, bool Reverse, bool IncludeIndex);

    /// <summary>Constant predicate and execution options for <see cref="StackInstructionKind.List_Find"/>.</summary>
    public ListFindOptions? Find { get; init; }

    /// <summary>Frame-local cursor ID, initialization direction, and optional result selection.</summary>
    public sealed record ListCursorOptions(int Id, bool Reverse = false, int? Projection = null);

    /// <summary>Metadata for a list cursor instruction.</summary>
    public ListCursorOptions? Cursor { get; init; }

    /// <summary>Width in bits of a word opcode: 16, 32, or 64.</summary>
    public int? WordWidth { get; init; }

    /// <summary>Two constant bounds of a closed integer interval.</summary>
    public sealed record InclusiveIntegerBounds(BigInteger Lower, BigInteger Upper);

    /// <summary>Inclusive bounds for a signed or unsigned constant range check.</summary>
    public InclusiveIntegerBounds? IntegerRange { get; init; }

    internal const int MaxInlineSwitchCases = 32;

    internal ExpressionTemplatePlan? TemplatePlan { get; init; }

    internal bool TemplateProducer { get; init; }

    /// <summary>
    /// Gets the only local index, throwing if this instruction does not have exactly one.
    /// </summary>
    public int SingleLocalIndex =>
        !LocalIndices.IsDefault && LocalIndices.Length is 1
        ?
        LocalIndices[0]
        :
        throw new InvalidOperationException($"Expected exactly one local index for {Kind}.");

    /// <summary>
    /// The linked target stack-frame instructions, delegated from <see cref="OptimizedInvocation"/>.
    /// </summary>
    public StackFrameInstructions? LinkedStackFrameInstructions =>
        OptimizedInvocation?.LinkedStackFrameInstructions;

    /// <inheritdoc/>
    public virtual bool Equals(StackInstruction? other)
    {
        if (ReferenceEquals(this, other))
            return true;

        if (other is null ||
            Kind != other.Kind ||
            Slots != other.Slots ||
            IntegerLiteral != other.IntegerLiteral ||
            IntegerRange != other.IntegerRange ||
            Find != other.Find ||
            Cursor != other.Cursor ||
            WordWidth != other.WordWidth ||
            !LocalIndices.AsSpan().SequenceEqual(other.LocalIndices.AsSpan()) ||
            !LiteralItemIndices.AsSpan().SequenceEqual(other.LiteralItemIndices.AsSpan()) ||
            PopCount != other.PopCount ||
            SkipCount != other.SkipCount ||
            TakeCount != other.TakeCount ||
            JumpOffset != other.JumpOffset ||
            ShiftCount != other.ShiftCount ||
            TemplateProducer != other.TemplateProducer ||
            OptimizedInvocation != other.OptimizedInvocation ||
            !ValueMapsEqual(ValueMap, other.ValueMap) ||
            !EqualityComparer<ImmutableDictionary<PineValue, int>?>.Default.Equals(
                SwitchJumpTable,
                other.SwitchJumpTable) ||
            !SliceSwitchCases.Equals(other.SliceSwitchCases))
        {
            return false;
        }

        if (Literal is null || other.Literal is null)
            return Literal is null && other.Literal is null;

        return PineValueInProcess.AreEqual(Literal, other.Literal);
    }

    /// <inheritdoc/>
    public override int GetHashCode()
    {
        var hashCode = new HashCode();

        hashCode.Add(Kind);
        hashCode.Add(Slots);
        hashCode.Add(TemplateProducer);
        hashCode.Add(Literal?.Evaluate());
        hashCode.Add(IntegerLiteral);
        hashCode.Add(PopCount);

        if (IntegerRange is not null)
            hashCode.Add(IntegerRange);

        if (Find is not null)
            hashCode.Add(Find);

        if (Cursor is not null)
            hashCode.Add(Cursor);

        if (WordWidth is not null)
            hashCode.Add(WordWidth);

        if (!LocalIndices.IsDefault)
        {
            foreach (var localIndex in LocalIndices)
                hashCode.Add(localIndex);
        }

        foreach (var index in LiteralItemIndices.AsSpan())
            hashCode.Add(index);

        hashCode.Add(SkipCount);
        hashCode.Add(TakeCount);
        hashCode.Add(JumpOffset);
        hashCode.Add(ShiftCount);
        hashCode.Add(OptimizedInvocation);
        hashCode.Add(SwitchJumpTable);
        hashCode.Add(SliceSwitchCases);

        if (ValueMap is { } valueMap)
        {
            var mapHash = 0;

            foreach (var (key, value) in valueMap)
                mapHash ^= HashCode.Combine(key, value);

            hashCode.Add(valueMap.Count);
            hashCode.Add(mapHash);
        }

        return hashCode.ToHashCode();
    }

    private static bool ValueMapsEqual(
        ImmutableDictionary<PineValue, PineValue>? left,
        ImmutableDictionary<PineValue, PineValue>? right) =>
        ReferenceEquals(left, right) ||
        left is not null && right is not null && left.Count == right.Count &&
        left.All(entry => right.TryGetValue(entry.Key, out var value) && entry.Value.Equals(value));

    /// <summary>
    /// Creates a constant value selection with exactly one missing-key fallback:
    /// a literal result, or a relative jump that produces no result.
    /// </summary>
    public static StackInstruction Select_Value_Const(
        ImmutableDictionary<PineValue, PineValue> map,
        PineValue? fallbackValue = null,
        int? jumpOffset = null)
    {
        ArgumentNullException.ThrowIfNull(map);

        if ((fallbackValue is null) == (jumpOffset is null))
            throw new ArgumentException("Exactly one of fallbackValue and jumpOffset must be supplied.");

        return
            new(
                StackInstructionKind.Select_Value_Const,
                Literal: fallbackValue is null ? null : PineValueInProcess.CreateFullyRepresented(fallbackValue),
                JumpOffset: jumpOffset,
                ValueMap: map);
    }

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Return"/> instruction.
    /// </summary>
    public static readonly StackInstruction Return =
        new(StackInstructionKind.Return);

    /// <summary>
    /// Creates an unconditional jump instruction with the given offset.
    /// </summary>
    public static StackInstruction Jump_Unconditional(int offset) =>
        new(StackInstructionKind.Jump_Const, JumpOffset: offset);

    /// <summary>
    /// Creates a new instruction to jump to the specified offset from the current instruction
    /// if the input
    /// is equal to the given literal value.
    /// </summary>
    public static StackInstruction Jump_If_Equal(int offset, PineValue literal) =>
        new(
            StackInstructionKind.Jump_If_Equal_Const,
            JumpOffset: offset,
            Literal: PineValueInProcess.CreateFullyRepresented(literal));

    /// <summary>
    /// Jumps to the given offset if the input length equals the given integer.
    /// </summary>
    public static StackInstruction Jump_If_Length_Equal(int offset, BigInteger length) =>
        new(
            StackInstructionKind.Jump_If_Length_Equal_Const,
            JumpOffset: offset,
            IntegerLiteral: length);

    /// <summary>
    /// Creates a new instruction to jump to the specified offset if the input is true.
    /// This is a convenience wrapper around <see cref="Jump_If_Equal"/> using <see cref="PineKernelValues.TrueValue"/>.
    /// </summary>
    public static StackInstruction Jump_If_True(int offset) =>
        Jump_If_Equal(offset, PineKernelValues.TrueValue);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Push_Literal"/> instruction that pushes the given literal value onto the stack.
    /// </summary>
    public static StackInstruction Push_Literal(PineValue literal) =>
        new(
            StackInstructionKind.Push_Literal,
            Literal: PineValueInProcess.CreateFullyRepresented(literal));

    internal static StackInstruction Report_Malformed_Branch(PineValue branch, bool inlineEval = false) =>
        new(
            StackInstructionKind.Report_Malformed_Branch,
            Literal: PineValueInProcess.CreateFullyRepresented(branch),
            TakeCount: inlineEval ? 1 : null);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Local_Set"/> instruction that copies the top stack value
    /// into the local variable at the given index.
    /// </summary>
    public static StackInstruction Local_Set(int index) =>
        Local_Set([index]);

    /// <summary>
    /// Creates a multi-local store, reading stack entries starting at the top in index order.
    /// </summary>
    public static StackInstruction Local_Set(ImmutableArray<int> indices, int popCount = 0) =>
        indices.IsDefaultOrEmpty || popCount < 0
        ?
        throw new ArgumentException("Local indices must not be empty and pop count must not be negative.")
        :
        new(StackInstructionKind.Local_Set, LocalIndices: indices, PopCount: popCount);

    /// <summary>
    /// Creates an instruction to store a literal directly in a local without using the stack.
    /// </summary>
    public static StackInstruction Local_Set_Literal(int index, PineValue literal) =>
        new(
            StackInstructionKind.Local_Set_Literal,
            Literal: PineValueInProcess.CreateFullyRepresented(literal),
            LocalIndices: [index]);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Local_Set"/> instruction that copies
    /// values from the stack into descending local indexes.
    /// </summary>
    public static StackInstruction Local_Set_Descending(int index, int takeCount) =>
        takeCount < 1 || takeCount > index + 1
        ?
        throw new ArgumentOutOfRangeException(nameof(takeCount))
        :
        Local_Set([.. Enumerable.Range(0, takeCount).Select(depth => index - depth)]);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Local_Get"/> instruction that loads the local variable
    /// at the given index and pushes it onto the stack.
    /// </summary>
    public static StackInstruction Local_Get(int index) =>
        new(StackInstructionKind.Local_Get, LocalIndices: [index]);

    /// <summary>
    /// Creates an instruction that loads the given locals in order.
    /// </summary>
    public static StackInstruction Local_Get(ImmutableArray<int> indices) =>
        indices.IsDefaultOrEmpty
        ?
        throw new ArgumentException("At least one local index is required.", nameof(indices))
        :
        new(StackInstructionKind.Local_Get, LocalIndices: indices);

    /// <summary>
    /// Updates the local index of a single-local operation.
    /// </summary>
    public StackInstruction WithLocalIndex(int index) =>
        LocalIndices.IsDefault || LocalIndices.Length != 1
        ?
        throw new InvalidOperationException("Cannot replace the index of an instruction without exactly one local.")
        :
        this with { LocalIndices = [index] };

    /// <summary>
    /// Creates an instruction to add an integer constant to a local without using the stack.
    /// </summary>
    public static StackInstruction Local_Int_Add_Const(int localIndex, BigInteger integerLiteral) =>
        Local_Int_Add_Const([localIndex], integerLiteral);

    /// <summary>
    /// Adds the same constant to each selected local.
    /// </summary>
    public static StackInstruction Local_Int_Add_Const(ImmutableArray<int> localIndices, BigInteger integerLiteral) =>
        localIndices.IsDefaultOrEmpty
        ?
        throw new ArgumentException("At least one local index is required.", nameof(localIndices))
        :
        new(StackInstructionKind.Local_Int_Add_Const, LocalIndices: localIndices, IntegerLiteral: integerLiteral);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Local_Get_Skip_Head_Const"/> instruction.
    /// </summary>
    public static StackInstruction Local_Get_Skip_Head_Const(
        int localIndex,
        int skipCount) =>
        Local_Get_Skip_Head_Const([localIndex], skipCount);

    /// <summary>
    /// Loads the element at the same position from each selected local.
    /// </summary>
    public static StackInstruction Local_Get_Skip_Head_Const(ImmutableArray<int> localIndices, int skipCount) =>
        localIndices.IsDefaultOrEmpty
        ?
        throw new ArgumentException("At least one local index is required.", nameof(localIndices))
        :
        new(StackInstructionKind.Local_Get_Skip_Head_Const, LocalIndices: localIndices, SkipCount: skipCount);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Build_List"/> instruction that builds a list
    /// from the specified inputs.
    /// </summary>
    public static StackInstruction Build_List(int takeCount) =>
        new(StackInstructionKind.Build_List, TakeCount: takeCount);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Build_List_With_Prefix"/> instruction that builds a list
    /// with the given literal prefix and the specified inputs.
    /// </summary>
    public static StackInstruction Build_List_With_Prefix(PineValue.ListValue prefix, int takeCount) =>
        new(
            StackInstructionKind.Build_List_With_Prefix,
            Literal: PineValueInProcess.CreateFullyRepresented(prefix),
            TakeCount: takeCount);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Pop"/> instruction that drops one value.
    /// </summary>
    public static readonly StackInstruction Pop =
        new(StackInstructionKind.Pop, PopCount: 1);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Pop"/> instruction that drops the given number
    /// of values from the top of the stack.
    /// </summary>
    public static StackInstruction PopMultiple(int popCount) =>
        new(StackInstructionKind.Pop, PopCount: popCount);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Length"/> instruction.
    /// </summary>
    public static readonly StackInstruction Length =
        new(StackInstructionKind.Length);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Length_Equal_Const"/> instruction that checks
    /// if the length of the input equals the given integer constant.
    /// </summary>
    public static StackInstruction Length_Equal_Const(BigInteger integerLiteral) =>
        new(StackInstructionKind.Length_Equal_Const, IntegerLiteral: integerLiteral);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Reverse"/> instruction.
    /// </summary>
    public static readonly StackInstruction Reverse =
        new(StackInstructionKind.Reverse);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Head_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Head_Generic =
        new(StackInstructionKind.Head_Generic);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Concat_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Concat_Generic =
        new(StackInstructionKind.Concat_Generic);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Equal_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Equal_Generic =
        new(StackInstructionKind.Equal_Generic);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Negate"/> instruction.
    /// </summary>
    public static readonly StackInstruction Negate =
        new(StackInstructionKind.Negate);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Int_Less_Than_Const"/> instruction that checks
    /// if the input is less than the given integer constant.
    /// </summary>
    public static StackInstruction Int_Less_Than_Const(BigInteger integerLiteral) =>
        new(StackInstructionKind.Int_Less_Than_Const, IntegerLiteral: integerLiteral);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Int_Add_Const"/> instruction that adds
    /// the given integer constant to the input.
    /// </summary>
    public static StackInstruction Int_Add_Const(BigInteger integerLiteral) =>
        new(StackInstructionKind.Int_Add_Const, IntegerLiteral: integerLiteral);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Int_Unsigned_Add_Const"/> instruction that interprets
    /// the input as an unsigned integer and adds the given integer constant.
    /// </summary>
    public static StackInstruction Int_Unsigned_Add_Const(BigInteger integerLiteral) =>
        new(StackInstructionKind.Int_Unsigned_Add_Const, IntegerLiteral: integerLiteral);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Int_Add_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Int_Add_Binary =
        new(StackInstructionKind.Int_Add_Binary);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Int_Add_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Int_Add_Generic =
        new(StackInstructionKind.Int_Add_Generic);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Int_Mul_Const_Add_Binary"/> instruction that multiplies
    /// input 1 by the given integer constant and adds it to input 0.
    /// </summary>
    public static StackInstruction Int_Mul_Const_Add_Binary(BigInteger integerLiteral) =>
        new(StackInstructionKind.Int_Mul_Const_Add_Binary, IntegerLiteral: integerLiteral);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Int_Mul_Const"/> instruction that multiplies
    /// the input by the given integer constant.
    /// </summary>
    public static StackInstruction Int_Mul_Const(BigInteger integerLiteral) =>
        new(StackInstructionKind.Int_Mul_Const, IntegerLiteral: integerLiteral);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Int_Mul_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Int_Mul_Binary =
        new(StackInstructionKind.Int_Mul_Binary);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Int_Mul_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Int_Mul_Generic =
        new(StackInstructionKind.Int_Mul_Generic);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Skip_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Skip_Binary =
        new(StackInstructionKind.Skip_Binary);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Skip_Const"/> instruction that skips
    /// the given constant number of elements from the input.
    /// </summary>
    public static StackInstruction Skip_Const(int skipCount) =>
        new(StackInstructionKind.Skip_Const, SkipCount: skipCount);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_Not"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_Not =
        new(StackInstructionKind.Bit_Not);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_And_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_And_Generic =
        new(StackInstructionKind.Bit_And_Generic);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Skip_Head_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Skip_Head_Binary =
        new(StackInstructionKind.Skip_Head_Binary);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Slice_Skip_Var_Take_Const"/> instruction
    /// that slices with a variable skip offset and a constant take count.
    /// </summary>
    public static StackInstruction Slice_Skip_Var_Take_Const(
        int takeCount) =>
        new(StackInstructionKind.Slice_Skip_Var_Take_Const, TakeCount: takeCount);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Skip_Head_Const"/> instruction
    /// that gets the element at the given constant index from the input.
    /// </summary>
    public static StackInstruction Skip_Head_Const(
        int skipCount) =>
        new(StackInstructionKind.Skip_Head_Const, SkipCount: skipCount);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Skip_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Skip_Generic =
        new(StackInstructionKind.Skip_Generic);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Take_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Take_Generic =
        new(StackInstructionKind.Take_Generic);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Take_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Take_Binary =
        new(StackInstructionKind.Take_Binary);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Take_Const"/> instruction that takes
    /// the given constant number of elements from the beginning of the input.
    /// </summary>
    public static StackInstruction Take_Const(int takeCount) =>
        new(StackInstructionKind.Take_Const, TakeCount: takeCount);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Take_Last_Const"/> instruction that takes
    /// the given constant number of elements from the end of the input.
    /// </summary>
    public static StackInstruction Take_Last_Const(int takeCount) =>
        new(StackInstructionKind.Take_Last_Const, TakeCount: takeCount);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Concat_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Concat_Binary =
        new(StackInstructionKind.Concat_Binary);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Prepend_List_Items"/> instruction that prepends
    /// the specified input items to the target list.
    /// </summary>
    public static StackInstruction Prepend_List_Items(int takeCount) =>
        new(StackInstructionKind.Prepend_List_Items, TakeCount: takeCount);

    /// <summary>
    /// Creates an <see cref="StackInstructionKind.Append_List_Items"/> instruction that appends
    /// the specified input items to the target list.
    /// </summary>
    public static StackInstruction Append_List_Items(int takeCount) =>
        new(StackInstructionKind.Append_List_Items, TakeCount: takeCount);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Equal_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Equal_Binary =
        new(StackInstructionKind.Equal_Binary);

    /// <summary>A pre-built <see cref="StackInstructionKind.Equal_Any_Binary"/> instruction.</summary>
    public static readonly StackInstruction Equal_Any_Binary =
        new(StackInstructionKind.Equal_Any_Binary);

    /// <summary>Creates a membership test against a constant list.</summary>
    public static StackInstruction Equal_Any_Const(PineValue.ListValue members) =>
        new(StackInstructionKind.Equal_Any_Const, Literal: PineValueInProcess.Create(members));

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Not_Equal_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Not_Equal_Binary =
        new(StackInstructionKind.Not_Equal_Binary);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Not_Equal_Binary_Const"/> instruction that checks
    /// if the input is not equal to the given literal.
    /// </summary>
    public static StackInstruction Not_Equal_Binary_Const(PineValue literal) =>
        new(
            StackInstructionKind.Not_Equal_Binary_Const,
            Literal: PineValueInProcess.CreateFullyRepresented(literal));

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Equal_Binary_Const"/> instruction that checks
    /// if the input is equal to the given literal.
    /// </summary>
    public static StackInstruction Equal_Binary_Const(PineValue literal) =>
        new(
            StackInstructionKind.Equal_Binary_Const,
            Literal: PineValueInProcess.CreateFullyRepresented(literal));

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Is_List_Value"/> instruction.
    /// </summary>
    public static readonly StackInstruction Is_List_Value =
        new(StackInstructionKind.Is_List_Value);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Is_Blob_Value"/> instruction.
    /// </summary>
    public static readonly StackInstruction Is_Blob_Value =
        new(StackInstructionKind.Is_Blob_Value);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Int_Is_Sorted_Asc_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Int_Is_Sorted_Asc_Generic =
        new(StackInstructionKind.Int_Is_Sorted_Asc_Generic);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Int_Less_Than_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Int_Less_Than_Binary =
        new(StackInstructionKind.Int_Less_Than_Binary);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Int_Less_Than_Or_Equal_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Int_Less_Than_Or_Equal_Binary =
        new(StackInstructionKind.Int_Less_Than_Or_Equal_Binary);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Eval_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Eval_Binary =
        new(StackInstructionKind.Eval_Binary);

    /// <summary>A pre-built <see cref="StackInstructionKind.List_Map"/> instruction.</summary>
    public static readonly StackInstruction List_Map =
        new(StackInstructionKind.List_Map);

    /// <summary>A pre-built <see cref="StackInstructionKind.List_Distinct_Equal"/> instruction.</summary>
    public static readonly StackInstruction List_Distinct_Equal =
        new(StackInstructionKind.List_Distinct_Equal);

    /// <summary>Replaces one item, leaving non-lists and invalid indices unchanged.</summary>
    public static readonly StackInstruction List_Set_Index =
        new(StackInstructionKind.List_Set_Index);

    /// <summary>
    /// Creates a fused multi-eval instruction.
    /// </summary>
    public static StackInstruction Eval_Multi(int count) =>
        new(StackInstructionKind.Eval_Multi, TakeCount: count);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Eval_Const"/> instruction that evaluates
    /// the given encoded expression using the input as the environment.
    /// </summary>
    public static StackInstruction Eval_Const(PineValue expressionValue) =>
        new(
            StackInstructionKind.Eval_Const,
            Literal: PineValueInProcess.CreateFullyRepresented(expressionValue));

    internal static StackInstruction CreateTemplate(
        ExpressionTemplatePlan plan,
        bool producer) =>
        Eval_Const(plan.TemplateValue) with { TemplatePlan = plan, TemplateProducer = producer };

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Invoke_StackFrame_Const"/> instruction that invokes
    /// the given expression as a stack frame, forwarding the arguments described by the interface.
    /// The expression is automatically encoded.
    /// </summary>
    public static StackInstruction Invoke_StackFrame_Const(
        Expression expression,
        StaticFunctionInterface invocationInterface) =>
        Invoke_StackFrame_Const(
            expression,
            expressionEncoded: ExpressionEncoding.EncodeExpressionAsValue(expression),
            invocationInterface);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Invoke_StackFrame_Const"/> instruction that invokes
    /// the given expression as a stack frame, forwarding the specified input arguments.
    /// Uses the provided pre-encoded expression value.
    /// </summary>
    public static StackInstruction Invoke_StackFrame_Const(
        Expression expression,
        PineValue expressionEncoded,
        StaticFunctionInterface invocationInterface) =>
        new(
            StackInstructionKind.Invoke_StackFrame_Const,
            TakeCount: invocationInterface.ParamsPaths.Count,
            OptimizedInvocation: new DirectInvocation(expression, expressionEncoded, invocationInterface));

    internal static StackInstruction Invoke_StackFrame_Const(
        InternalExpression.Expression expression,
        PineValue expressionEncoded,
        StaticFunctionInterface invocationInterface) =>
        new(
            StackInstructionKind.Invoke_StackFrame_Const,
            TakeCount: invocationInterface.ParamsPaths.Count,
            OptimizedInvocation: new DirectInvocation(expression, expressionEncoded, invocationInterface));

    /// <summary>
    /// Links the target stack-frame instructions for this instruction's <see cref="OptimizedInvocation"/>.
    /// Only valid for instructions with <see cref="StackInstructionKind.Invoke_StackFrame_Const"/> kind.
    /// </summary>
    public void SetLinkedStackFrameInstructions(
        StackFrameInstructions linkedStackFrameInstructions)
    {
        if (Kind is not StackInstructionKind.Invoke_StackFrame_Const)
        {
            throw new InvalidOperationException(
                "Can link stack-frame instructions only for " +
                nameof(StackInstructionKind.Invoke_StackFrame_Const) + ".");
        }

        if (OptimizedInvocation is not { } invocation)
        {
            throw new InvalidOperationException(
                "Cannot link: " + nameof(OptimizedInvocation) + " is null.");
        }

        invocation.SetLinkedStackFrameInstructions(linkedStackFrameInstructions);
    }

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Bit_And_Const"/> instruction that computes
    /// the bitwise AND of the input with the given constant.
    /// </summary>
    public static StackInstruction Bit_And_Const(PineValue blobValue) =>
        new(
            StackInstructionKind.Bit_And_Const,
            Literal: PineValueInProcess.CreateFullyRepresented(blobValue));

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_And_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_And_Binary =
        new(StackInstructionKind.Bit_And_Binary);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_Or_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_Or_Generic =
        new(StackInstructionKind.Bit_Or_Generic);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Bit_Or_Const"/> instruction that computes
    /// the bitwise OR of the input with the given constant.
    /// </summary>
    public static StackInstruction Bit_Or_Const(PineValue blobValue) =>
        new(
            StackInstructionKind.Bit_Or_Const,
            Literal: PineValueInProcess.CreateFullyRepresented(blobValue));

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_Or_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_Or_Binary =
        new(StackInstructionKind.Bit_Or_Binary);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_Xor_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_Xor_Generic =
        new(StackInstructionKind.Bit_Xor_Generic);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_Xor_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_Xor_Binary =
        new(StackInstructionKind.Bit_Xor_Binary);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Bit_Shift_Left_Const"/> instruction that shifts
    /// the input left by the given constant number of bits.
    /// </summary>
    public static StackInstruction Bit_Shift_Left_Const(int shiftCount) =>
        new(StackInstructionKind.Bit_Shift_Left_Const, ShiftCount: shiftCount);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_Shift_Left_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_Shift_Left_Binary =
        new(StackInstructionKind.Bit_Shift_Left_Binary);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_Shift_Left_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_Shift_Left_Generic =
        new(StackInstructionKind.Bit_Shift_Left_Generic);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Bit_Shift_Right_Const"/> instruction that shifts
    /// the input right by the given constant number of bits.
    /// </summary>
    public static StackInstruction Bit_Shift_Right_Const(int shiftCount) =>
        new(StackInstructionKind.Bit_Shift_Right_Const, ShiftCount: shiftCount);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_Shift_Right_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_Shift_Right_Binary =
        new(StackInstructionKind.Bit_Shift_Right_Binary);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Bit_Shift_Right_Generic"/> instruction.
    /// </summary>
    public static readonly StackInstruction Bit_Shift_Right_Generic =
        new(StackInstructionKind.Bit_Shift_Right_Generic);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Int_Less_Than_Or_Equal_Const"/> instruction that checks
    /// if the input is less than or equal to the given integer constant.
    /// </summary>
    public static StackInstruction Int_Less_Than_Or_Equal_Const(BigInteger integerLiteral) =>
        new(StackInstructionKind.Int_Less_Than_Or_Equal_Const, IntegerLiteral: integerLiteral);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Int_Greater_Than_Or_Equal_Const"/> instruction that checks
    /// if the input is greater than or equal to the given integer constant.
    /// </summary>
    public static StackInstruction Int_Greater_Than_Or_Equal_Const(BigInteger integerLiteral) =>
        new(StackInstructionKind.Int_Greater_Than_Or_Equal_Const, IntegerLiteral: integerLiteral);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const"/> instruction that
    /// interprets the input as an unsigned integer and checks if it is less than or equal to the given constant.
    /// </summary>
    public static StackInstruction Int_Unsigned_Less_Than_Or_Equal_Const(BigInteger integerLiteral) =>
        new(StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const, IntegerLiteral: integerLiteral);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const"/> instruction that
    /// interprets the input as an unsigned integer and checks if it is greater than or equal to the given constant.
    /// </summary>
    public static StackInstruction Int_Unsigned_Greater_Than_Or_Equal_Const(BigInteger integerLiteral) =>
        new(StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const, IntegerLiteral: integerLiteral);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Slice_Skip_Var_Take_Var"/> instruction.
    /// </summary>
    public static readonly StackInstruction Slice_Skip_Var_Take_Var =
        new(StackInstructionKind.Slice_Skip_Var_Take_Var);

    /// <summary>
    /// A pre-built <see cref="StackInstructionKind.Logical_And_Binary"/> instruction.
    /// </summary>
    public static readonly StackInstruction Logical_And_Binary =
        new(StackInstructionKind.Logical_And_Binary);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Blob_Trim_Leading_Zeros"/> instruction that trims
    /// leading zero bytes from a blob, keeping at least the given number of bytes.
    /// </summary>
    public static StackInstruction Blob_Trim_Leading_Zeros(int minRemainingCount) =>
        new(StackInstructionKind.Blob_Trim_Leading_Zeros, TakeCount: minRemainingCount);

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Slice_Skip_Var_Equal_Const"/> instruction that checks whether
    /// the source slice, skipping a variable count and taking the literal's length, equals the given literal.
    /// </summary>
    public static StackInstruction Slice_Skip_Var_Equal_Const(PineValue literal) =>
        new(
            StackInstructionKind.Slice_Skip_Var_Equal_Const,
            Literal: PineValueInProcess.CreateFullyRepresented(literal));

    /// <summary>Creates a window membership test against non-empty keys.</summary>
    public static StackInstruction Slice_Skip_Var_Equal_Any_Const(
        PineValue.ListValue members,
        BigInteger skipCountMultiplier) =>
        new(
            StackInstructionKind.Slice_Skip_Var_Equal_Any_Const,
            Literal: PineValueInProcess.Create(members),
            IntegerLiteral: skipCountMultiplier);

    /// <summary>Finds the first non-matching cursor or the end of the sequence.</summary>
    public static StackInstruction Scan_Slice_While_Const(PineValue.ListValue keys, int step) =>
        new(StackInstructionKind.Scan_Slice_While_Const, Literal: PineValueInProcess.Create(keys), SkipCount: step);

    /// <summary>Finds the first matching cursor or the end of the sequence.</summary>
    public static StackInstruction Scan_Slice_Until_Const(PineValue.ListValue keys, int step) =>
        new(StackInstructionKind.Scan_Slice_Until_Const, Literal: PineValueInProcess.Create(keys), SkipCount: step);

    /// <summary>
    /// Jumps on a match and writes the item and, optionally, its zero-based index in the original list.
    /// A miss falls through without writing either slot.
    /// </summary>
    public static StackInstruction List_Find(
        Expression predicate,
        int captureCount,
        int foundJumpOffset,
        bool reverse = false,
        bool includeIndex = false) =>
        new(StackInstructionKind.List_Find, JumpOffset: foundJumpOffset)
        {
            Find = new(predicate, captureCount, reverse, includeIndex)
        };

    /// <summary>Starts or restarts a cursor over the list in the input slot.</summary>
    public static StackInstruction List_Cursor_Init(int cursorId, bool reverse = false) =>
        new(StackInstructionKind.List_Cursor_Init) { Cursor = new(cursorId, reverse) };

    /// <summary>
    /// Advances a cursor and yields the item (or the selected field).
    /// On exhaustion, jumps by <paramref name="exhaustedJumpOffset"/> without writing the output.
    /// </summary>
    public static StackInstruction List_Cursor_Next(
        int cursorId,
        int exhaustedJumpOffset,
        int? projection = null) =>
        new(StackInstructionKind.List_Cursor_Next, JumpOffset: exhaustedJumpOffset)
        {
            Cursor = new(cursorId, Projection: projection)
        };

    /// <summary>Reads the original zero-based index of the last successful advance before exhaustion.</summary>
    public static StackInstruction List_Cursor_Index(int cursorId) =>
        new(StackInstructionKind.List_Cursor_Index) { Cursor = new(cursorId) };

    /// <summary>
    /// Creates a <see cref="StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const"/>
    /// instruction using the given cases, relative jump offsets, and skip-count multiplier.
    /// </summary>
    public static StackInstruction Switch_Jump_If_Slice_Skip_Var_Equal_Const(
        ImmutableArray<SliceSwitchCase> cases,
        BigInteger skipCountMultiplier)
    {
        if (cases.IsDefault)
            throw new ArgumentException("Slice switch cases must be initialized.", nameof(cases));

        var literals = new HashSet<PineValue>();
        var casesSpan = cases.AsSpan();

        for (var i = 0; i < casesSpan.Length; ++i)
        {
            if (!literals.Add(casesSpan[i].Literal))
            {
                throw new ArgumentException(
                    "Slice switch case literals must be distinct.",
                    nameof(cases));
            }
        }

        return
            new(
                StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const,
                IntegerLiteral: skipCountMultiplier,
                SliceSwitchCases: cases);
    }


    /// <inheritdoc/>
    public override string ToString()
    {
        return
            RenderInstructionDisplay(
                this,
                LiteralDisplayStringDefault);
    }

    private static string RenderLocalIndices(
        ImmutableArray<int> indices,
        Func<PineValue, string> literalDisplayString) =>
        indices.IsDefaultOrEmpty
        ?
        "[ ]"
        :
        indices.Length > 32
        ?
        literalDisplayString(StackInstructionMetadataEncoding.EncodePath(indices))
        :
        "[ " + string.Join(", ", indices) + " ]";

    /// <summary>
    /// Renders a human-readable display string for a single instruction,
    /// optionally reporting whole list prefixes even when only their items are displayed.
    /// </summary>
    public static string RenderInstructionDisplay(
        StackInstruction instruction,
        Func<PineValue, string> literalDisplayString,
        int? detailLinesIndent = 2,
        int? instructionIndex = null,
        Func<Expression, string>? renderExpression = null,
        InstructionDisplay? displayOverride = null,
        Action<PineValue>? observeValue = null)
    {
        if (displayOverride is null)
            _ = GetArity(instruction);

        var rendered =
            displayOverride ??
            GetDisplay(
                instruction,
                literalDisplayString,
                renderExpression,
                instructionIndex,
                observeValue);

        var argumentsText =
            rendered.Arguments.Count is 0
            ?
            ""
            :
            " (" +
            string.Join(", ", rendered.Arguments)
            + ")";

        var renderAsSubtraction =
            displayOverride is null &&
            instruction.Kind is StackInstructionKind.Int_Mul_Const_Add_Binary &&
            instruction.IntegerLiteral == BigInteger.MinusOne;

        var instructionName = renderAsSubtraction ? "Int_Sub_Binary" : instruction.Kind.ToString();

        var headerText =
            instructionName + argumentsText +
            (displayOverride is null &&
            instruction.Kind is StackInstructionKind.Local_Set &&
            instruction.PopCount is > 0
            ?
            ", Pop(" + instruction.PopCount + ")"
            :
            "");

        if (displayOverride is null && instruction.Slots is { } slots)
        {
            string Names(ImmutableArray<int> indices) =>
                indices.Length <= 32
                ?
                string.Join(", ", indices.Select(i => "s" + i.ToString(CultureInfo.InvariantCulture)))
                :
                literalDisplayString(StackInstructionMetadataEncoding.EncodePath(indices));

            headerText =
                (slots.Outputs.IsEmpty ? "" : Names(slots.Outputs) + " <- ") +
                headerText +
                (slots.Inputs.IsEmpty || instruction.Kind is StackInstructionKind.Build_List_With_Literals
                ?
                ""
                :
                " " + Names(slots.Inputs));
        }

        if (rendered.DetailLines.Count is 0 || !detailLinesIndent.HasValue)
            return headerText;

        var indent = new string(' ', detailLinesIndent.Value);

        var stringBuilder = new System.Text.StringBuilder(headerText);

        foreach (var line in rendered.DetailLines)
        {
            stringBuilder.Append('\n');
            stringBuilder.Append(indent);
            stringBuilder.Append(line);
        }

        return stringBuilder.ToString();
    }

    private static string RenderJumpOffset(int jumpOffset, int? instructionIndex) =>
        jumpOffset.ToString() +
        (instructionIndex is { } currentIndex
        ?
        ", " + unchecked(currentIndex + jumpOffset)
        :
        "");

    /// <summary>
    /// Renders a human-readable display string for an invocation expression.
    /// </summary>
    public static string RenderInvocationExpression(
        Expression expression)
    {
        return
            "hash 0x" +
            Convert.ToHexStringLower(
                PineValueHashTree.ComputeHash(ExpressionEncoding.EncodeExpressionAsValue(expression)).Span)[..8];
    }

    /// <summary>
    /// Returns a default human-readable display string for a <see cref="PineValue"/>,
    /// showing type, size, and a compact representation of the content.
    /// </summary>
    public static string LiteralDisplayStringDefault(PineValue value)
    {
        var hash =
            "hash 0x" + Convert.ToHexStringLower(PineValueHashTree.ComputeHash(value).Span)[..8];

        return value switch
        {
            PineValue.BlobValue blob =>
            "Blob [" +
            CommandLineInterface.FormatIntegerForDisplay(blob.Bytes.Length) +
            "] ("
            +
            (blob.Bytes.Length <= 32 &&
            IntegerEncoding.ParseSignedIntegerStrict(blob.Bytes.Span).IsOkOrNullable() is { } asInt
            ?
            "int " + asInt.ToString(CultureInfo.InvariantCulture)
            :
            blob.Bytes.Length <= 32
            ?
            "0x" + Convert.ToHexStringLower(blob.Bytes.Span) + " | " + hash
            :
            hash)
            +
            ")",

            PineValue.ListValue list =>
            "List [" +
            CommandLineInterface.FormatIntegerForDisplay(list.Items.Length) +
            "] (" +
            CommandLineInterface.FormatIntegerForDisplay(list.NodesCount) +
            " | " + hash + ")",

            _ =>
            throw new NotImplementedException(
                "Unknown PineValue: " + value)
        };
    }

    private static string? RenderIntegerLiteral(
        BigInteger? integer,
        Func<PineValue, string> literalDisplayString) =>
        integer is { } value ? RenderIntegerLiteral(value, literalDisplayString) : null;

    private static string RenderIntegerLiteral(BigInteger value, Func<PineValue, string> literalDisplayString) =>
        value.GetByteCount() <= 32
        ?
        value.ToString(CultureInfo.InvariantCulture)
        :
        literalDisplayString(IntegerEncoding.EncodeSignedInteger(value));


    /// <summary>
    /// Describes the operand counts and display arguments of a single instruction.
    /// For <see cref="StackInstructionKind.Select_Value_Const"/>, the output count describes
    /// fall-through; its missing-key jump produces no value.
    /// For <see cref="StackInstructionKind.List_Find"/>, outputs are on the match jump only.
    /// </summary>
    public record struct InstructionDetails(
        int InputCount,
        int OutputCount,
        Func<InstructionDisplay> Display)
    {
        /// <summary>
        /// Instance of delegate that returns an <see cref="InstructionDisplay"/> instance with no display arguments.
        /// </summary>
        public static readonly Func<InstructionDisplay> DisplayNoDetails = () => InstructionDisplay.NoDetails;
    }

    /// <summary>
    /// Describes the display arguments of a single instruction.
    /// </summary>
    public record struct InstructionDisplay(
        IReadOnlyList<string> Arguments,
        IReadOnlyList<string> DetailLines)
    {
        /// <summary>
        /// Instance of <see cref="InstructionDisplay"/> with no display arguments.
        /// </summary>
        public static readonly InstructionDisplay NoDetails =
            new(Arguments: [], DetailLines: []);

        /// <summary>
        /// Construct an instance without <see cref="DetailLines"/>
        /// </summary>
        public static InstructionDisplay WithoutDetailLines(IReadOnlyList<string> arguments) =>
            new(Arguments: arguments, DetailLines: []);
    }

    /// <summary>
    /// Operand counts on success. A miss in <see cref="StackInstructionKind.Select_Value_Const"/>
    /// or <see cref="StackInstructionKind.List_Find"/>, or exhaustion in
    /// <see cref="StackInstructionKind.List_Cursor_Next"/>, does not define a result.
    /// </summary>
    public readonly record struct OperandArity(int InputCount, int OutputCount);

    /// <summary>Obtains semantic operand counts without allocating or preparing display metadata.</summary>
    public static OperandArity GetArity(StackInstruction instruction) =>
        instruction.Kind switch
        {
            StackInstructionKind.Push_Literal or StackInstructionKind.Load_Literal =>
            new(InputCount: 0, OutputCount: 1),

            StackInstructionKind.Copy_Slots =>
            new(instruction.TakeCount ?? 0, instruction.TakeCount ?? 0),

            StackInstructionKind.Copy_Slot => new(1, 1),
            StackInstructionKind.Merge_Equal => new(2, 1),

            StackInstructionKind.List_Find =>
            new(checked(1 + (instruction.Find?.CaptureCount ?? 0)), instruction.Find?.IncludeIndex is true ? 2 : 1),

            StackInstructionKind.List_Cursor_Init => new(1, 0),
            StackInstructionKind.List_Cursor_Next or StackInstructionKind.List_Cursor_Index => new(0, 1),

            StackInstructionKind.Word_Load_Const => new(0, 1),

            StackInstructionKind.Word_From_Integer or StackInstructionKind.Word_From_Blob or
            StackInstructionKind.Word_To_Integer_Signed or StackInstructionKind.Word_To_Integer_Unsigned or
            StackInstructionKind.Word_To_Blob or StackInstructionKind.Word_Not =>
            new(1, 1),

            StackInstructionKind.Word_And or StackInstructionKind.Word_Or or StackInstructionKind.Word_Xor or
            StackInstructionKind.Word_Shift_Left or StackInstructionKind.Word_Shift_Right_Unsigned or
            StackInstructionKind.Word_Shift_Right_Signed =>
            new(2, 1),

            StackInstructionKind.Build_List_Or_Reuse =>
            new(checked((instruction.TakeCount ?? throw new FormatException("Missing item count.")) + 1), 1),

            StackInstructionKind.Account_Work => new(0, 0),

            StackInstructionKind.Clear_Slots =>
            new(instruction.TakeCount ?? 0, 0),

            StackInstructionKind.Load_Literals =>
            new(
                InputCount: 0,
                OutputCount: instruction.TakeCount ?? throw new InvalidOperationException("Missing literal count.")),

            StackInstructionKind.Report_Malformed_Branch =>
            new(InputCount: instruction.TakeCount ?? 0, OutputCount: 0),

            StackInstructionKind.Local_Set =>
            new(InputCount: instruction.PopCount ?? 0, OutputCount: 0),

            StackInstructionKind.Local_Set_Literal
            or StackInstructionKind.Local_Int_Add_Const
            or StackInstructionKind.Jump_Const =>
            new(InputCount: 0, OutputCount: 0),

            StackInstructionKind.Local_Get =>
            new(
                InputCount: 0,
                OutputCount:
                instruction.LocalIndices.IsDefaultOrEmpty
                ?
                throw new Exception("Missing LocalIndices for Local_Get instruction")
                :
                instruction.LocalIndices.Length),

            StackInstructionKind.Local_Get_Skip_Head_Const =>
            new(InputCount: 0, OutputCount: instruction.LocalIndices.Length),

            StackInstructionKind.Pop =>
            new(
                InputCount: instruction.PopCount ?? throw new Exception("Missing PopCount for Pop instruction"),
                OutputCount: 0),

            StackInstructionKind.Length
            or StackInstructionKind.Length_Equal_Const
            or StackInstructionKind.Concat_Generic
            or StackInstructionKind.Skip_Generic
            or StackInstructionKind.Skip_Const
            or StackInstructionKind.Take_Generic
            or StackInstructionKind.Take_Const
            or StackInstructionKind.Take_Last_Const
            or StackInstructionKind.Skip_Head_Const
            or StackInstructionKind.Head_Generic
            or StackInstructionKind.Reverse
            or StackInstructionKind.Equal_Binary_Const
            or StackInstructionKind.Equal_Any_Const
            or StackInstructionKind.Not_Equal_Binary_Const
            or StackInstructionKind.Equal_Generic
            or StackInstructionKind.Is_List_Value
            or StackInstructionKind.Is_Blob_Value
            or StackInstructionKind.Negate
            or StackInstructionKind.Int_Is_Sorted_Asc_Generic
            or StackInstructionKind.Int_In_Range_Const
            or StackInstructionKind.Int_Unsigned_In_Range_Const
            or StackInstructionKind.Int_Less_Than_Const
            or StackInstructionKind.Int_Less_Than_Or_Equal_Const
            or StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const
            or StackInstructionKind.Int_Greater_Than_Or_Equal_Const
            or StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const
            or StackInstructionKind.Eval_Const
            or StackInstructionKind.Int_Add_Const
            or StackInstructionKind.Int_Unsigned_Add_Const
            or StackInstructionKind.Int_Add_Generic
            or StackInstructionKind.Int_Mul_Const
            or StackInstructionKind.Int_Mul_Generic
            or StackInstructionKind.Bit_And_Generic
            or StackInstructionKind.Bit_And_Const
            or StackInstructionKind.Bit_Or_Generic
            or StackInstructionKind.Bit_Or_Const
            or StackInstructionKind.Bit_Xor_Generic
            or StackInstructionKind.Bit_Not
            or StackInstructionKind.Bit_Shift_Left_Const
            or StackInstructionKind.Bit_Shift_Left_Generic
            or StackInstructionKind.Bit_Shift_Right_Const
            or StackInstructionKind.Bit_Shift_Right_Generic
            or StackInstructionKind.Blob_Trim_Leading_Zeros
            or StackInstructionKind.List_Distinct_Equal
            or StackInstructionKind.Select_Value_Const =>
            new(InputCount: 1, OutputCount: 1),

            StackInstructionKind.Concat_Binary
            or StackInstructionKind.Slice_Skip_Var_Take_Const
            or StackInstructionKind.Skip_Binary
            or StackInstructionKind.Take_Binary
            or StackInstructionKind.Skip_Head_Binary
            or StackInstructionKind.Equal_Binary
            or StackInstructionKind.Equal_Any_Binary
            or StackInstructionKind.Equal_Any_List_Binary
            or StackInstructionKind.Not_Equal_Binary
            or StackInstructionKind.Int_Less_Than_Binary
            or StackInstructionKind.Int_Less_Than_Or_Equal_Binary
            or StackInstructionKind.Eval_Binary
            or StackInstructionKind.List_Map
            or StackInstructionKind.Int_Add_Binary
            or StackInstructionKind.Int_Mul_Const_Add_Binary
            or StackInstructionKind.Int_Mul_Binary
            or StackInstructionKind.Bit_And_Binary
            or StackInstructionKind.Bit_Or_Binary
            or StackInstructionKind.Bit_Xor_Binary
            or StackInstructionKind.Bit_Shift_Left_Binary
            or StackInstructionKind.Bit_Shift_Right_Binary
            or StackInstructionKind.Logical_And_Binary
            or StackInstructionKind.Scan_Slice_While_Const
            or StackInstructionKind.Scan_Slice_Until_Const
            or StackInstructionKind.Scan_Slice_While_Clamped_Const
            or StackInstructionKind.Scan_Slice_Until_Clamped_Const
            or StackInstructionKind.Slice_Skip_Var_Equal_Any_Const
            or StackInstructionKind.Slice_Skip_Var_Equal_Const =>
            new(InputCount: 2, OutputCount: 1),

            StackInstructionKind.Prepend_List_Items =>
            new(
                InputCount:
                (instruction.TakeCount ?? throw new Exception("Missing TakeCount for Prepend_List_Items instruction")) +
                1,
                OutputCount: 1),

            StackInstructionKind.Append_List_Items =>
            new(
                InputCount:
                (instruction.TakeCount ?? throw new Exception("Missing TakeCount for Append_List_Items instruction")) +
                1,
                OutputCount: 1),

            StackInstructionKind.Slice_Skip_Var_Take_Var or StackInstructionKind.List_Set_Index =>
            new(InputCount: 3, OutputCount: 1),

            StackInstructionKind.Build_List =>
            new(
                InputCount: instruction.TakeCount ?? throw new Exception("Missing TakeCount for BuildList instruction"),
                OutputCount: 1),

            StackInstructionKind.Build_List_With_Prefix or StackInstructionKind.Build_List_With_Literals =>
            new(
                InputCount:
                instruction.TakeCount ?? throw new FormatException($"Missing item slot count for {instruction.Kind}."),
                OutputCount: 1),

            StackInstructionKind.Jump_If_Equal_Const
            or StackInstructionKind.Jump_If_Length_Equal_Const
            or StackInstructionKind.Switch_Jump_If_Equal_Const =>
            new(InputCount: 1, OutputCount: 0),

            StackInstructionKind.Return =>
            new(InputCount: instruction.TakeCount ?? 1, OutputCount: 0),

            StackInstructionKind.Eval_Multi =>
            new(
                InputCount:
                (instruction.TakeCount ?? throw new Exception("Missing TakeCount for Eval_Multi instruction")) + 1,
                OutputCount: 1),

            StackInstructionKind.Invoke_StackFrame_Const =>
            new(
                InputCount:
                instruction.TakeCount ??
                throw new Exception("Missing TakeCount for Invoke_StackFrame_Const instruction"),
                OutputCount: instruction.OptimizedInvocation?.ReturnLayout.SlotCount ?? 1),

            StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const =>
            new(InputCount: 2, OutputCount: 0),

            var otherKind =>
            throw new NotImplementedException("Unknown StackInstructionKind: " + otherKind)
        };

    /// <summary>
    /// Gets operand counts and a deferred display for inspection. Production analyses should use
    /// <see cref="GetArity"/> instead.
    /// </summary>
    public static InstructionDetails GetDetails(StackInstruction instruction) =>
        GetDetails(instruction, LiteralDisplayStringDefault);

    /// <summary>Gets operand counts and a deferred, custom-formatted display for inspection.</summary>
    public static InstructionDetails GetDetails(
        StackInstruction instruction,
        Func<PineValue, string> literalDisplayString,
        Func<Expression, string>? renderExpression = null,
        int? instructionIndex = null,
        Action<PineValue>? observeValue = null)
    {
        var effect = GetArity(instruction);

        return
            new(
                effect.InputCount,
                effect.OutputCount,
                () => GetDisplay(instruction, literalDisplayString, renderExpression, instructionIndex, observeValue));
    }

    private static InstructionDisplay GetDisplay(
        StackInstruction instruction,
        Func<PineValue, string> literalDisplayString,
        Func<Expression, string>? renderExpression,
        int? instructionIndex,
        Action<PineValue>? observeValue) =>
        instruction.Kind switch
        {
            StackInstructionKind.Push_Literal or StackInstructionKind.Report_Malformed_Branch or
            StackInstructionKind.Load_Literals or StackInstructionKind.Load_Literal =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal
                    ?.Evaluate()
                    ?? throw new Exception(
                        "Missing Literal for " + instruction.Kind))
                ]),

            StackInstructionKind.Merge_Equal or StackInstructionKind.Copy_Slot or StackInstructionKind.Copy_Slots or
            StackInstructionKind.Account_Work or StackInstructionKind.Clear_Slots =>
            InstructionDisplay.WithoutDetailLines([]),

            StackInstructionKind.Build_List_With_Literals =>
            RenderMixedList(instruction, literalDisplayString),

            StackInstructionKind.Local_Set
            or StackInstructionKind.Local_Get =>
            InstructionDisplay.WithoutDetailLines(
                [RenderLocalIndices(instruction.LocalIndices, literalDisplayString)]),

            StackInstructionKind.Local_Set_Literal =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderLocalIndices(instruction.LocalIndices, literalDisplayString),
                literalDisplayString(
                    instruction.Literal?.Evaluate()
                    ?? throw new Exception("Missing Literal for LocalSetLiteral instruction"))
                ]),

            StackInstructionKind.Local_Int_Add_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderLocalIndices(instruction.LocalIndices, literalDisplayString),
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception("Missing IntegerLiteral for LocalIntAddConst instruction")
                ]),

            StackInstructionKind.Local_Get_Skip_Head_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderLocalIndices(instruction.LocalIndices, literalDisplayString),
                instruction.SkipCount?.ToString()
                ?? throw new Exception(
                    "Missing SkipCount for LocalGetSkipHeadConst instruction")
                ]),

            StackInstructionKind.Pop =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.PopCount?.ToString()
                ?? throw new Exception(
                    "Missing PopCount for Pop instruction")
                ]),

            StackInstructionKind.Length
            or StackInstructionKind.Concat_Generic
            or StackInstructionKind.Concat_Binary
            or StackInstructionKind.Slice_Skip_Var_Take_Var
            or StackInstructionKind.Skip_Generic
            or StackInstructionKind.Skip_Binary
            or StackInstructionKind.Take_Generic
            or StackInstructionKind.Take_Binary
            or StackInstructionKind.Skip_Head_Binary
            or StackInstructionKind.Head_Generic
            or StackInstructionKind.Reverse
            or StackInstructionKind.Equal_Binary
            or StackInstructionKind.Equal_Any_Binary
            or StackInstructionKind.Equal_Any_List_Binary
            or StackInstructionKind.Not_Equal_Binary
            or StackInstructionKind.Equal_Generic
            or StackInstructionKind.Is_List_Value
            or StackInstructionKind.Is_Blob_Value
            or StackInstructionKind.Negate
            or StackInstructionKind.Int_Is_Sorted_Asc_Generic
            or StackInstructionKind.Int_Less_Than_Binary
            or StackInstructionKind.Int_Less_Than_Or_Equal_Binary
            or StackInstructionKind.Eval_Binary
            or StackInstructionKind.List_Map
            or StackInstructionKind.List_Distinct_Equal
            or StackInstructionKind.List_Set_Index
            or StackInstructionKind.Int_Add_Binary
            or StackInstructionKind.Int_Add_Generic
            or StackInstructionKind.Int_Mul_Binary
            or StackInstructionKind.Int_Mul_Generic
            or StackInstructionKind.Bit_And_Generic
            or StackInstructionKind.Bit_And_Binary
            or StackInstructionKind.Bit_Or_Generic
            or StackInstructionKind.Bit_Or_Binary
            or StackInstructionKind.Bit_Xor_Generic
            or StackInstructionKind.Bit_Xor_Binary
            or StackInstructionKind.Bit_Not
            or StackInstructionKind.Bit_Shift_Left_Binary
            or StackInstructionKind.Bit_Shift_Left_Generic
            or StackInstructionKind.Bit_Shift_Right_Binary
            or StackInstructionKind.Bit_Shift_Right_Generic
            or StackInstructionKind.Logical_And_Binary
            or StackInstructionKind.Blob_Trim_Leading_Zeros =>
            InstructionDisplay.NoDetails,

            StackInstructionKind.Length_Equal_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for LengthEqualConst instruction")
                ]),

            StackInstructionKind.Prepend_List_Items =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.TakeCount?.ToString()
                ?? throw new Exception(
                    "Missing TakeCount for Prepend_List_Items instruction")
                ]),

            StackInstructionKind.Append_List_Items =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.TakeCount?.ToString()
                ?? throw new Exception(
                    "Missing TakeCount for Append_List_Items instruction")
                ]),

            StackInstructionKind.Slice_Skip_Var_Take_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.TakeCount?.ToString()
                ??
                throw new Exception(
                    "Missing TakeCount for SliceSkipVarTakeConst instruction")
                ]),

            StackInstructionKind.Skip_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.SkipCount?.ToString()
                ??
                throw new Exception(
                    "Missing SkipCount for SkipConst instruction")
                ]),

            StackInstructionKind.Take_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.TakeCount?.ToString()
                ??
                throw new Exception(
                    "Missing TakeCount for TakeConst instruction")
                ]),

            StackInstructionKind.Take_Last_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.TakeCount?.ToString()
                ??
                throw new Exception(
                    "Missing TakeCount for TakeLastConst instruction")
                ]),

            StackInstructionKind.Skip_Head_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.SkipCount?.ToString()
                ??
                throw new Exception(
                    "Missing SkipCount for SkipHeadConst instruction")
                ]),

            StackInstructionKind.Build_List =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.TakeCount?.ToString()
                ?? throw new Exception(
                    "Missing TakeCount for BuildList instruction")
                ]),

            StackInstructionKind.Build_List_Or_Reuse when instruction.Literal is null =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.TakeCount!.Value.ToString(CultureInfo.InvariantCulture)
                ]),

            StackInstructionKind.Build_List_With_Prefix or StackInstructionKind.Build_List_Or_Reuse =>
            Render_Build_List_With_Prefix_Details(instruction, literalDisplayString, observeValue),

            StackInstructionKind.Equal_Binary_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal
                    ?.Evaluate()
                    ?? throw new Exception(
                        "Missing Literal for EqualBinaryConst instruction"))
                ]),

            StackInstructionKind.Not_Equal_Binary_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal
                    ?.Evaluate()
                    ?? throw new Exception(
                        "Missing Literal for NotEqualBinaryConst instruction"))
                ]),

            StackInstructionKind.Int_Less_Than_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for IntLessThanConst instruction")
                ]),

            StackInstructionKind.Int_In_Range_Const or StackInstructionKind.Int_Unsigned_In_Range_Const when instruction.IntegerRange is { } range =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(range.Lower, literalDisplayString),
                RenderIntegerLiteral(range.Upper, literalDisplayString)
                ]),

            StackInstructionKind.Int_Less_Than_Or_Equal_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for IntLessThanOrEqualConst instruction")
                ]),

            StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for Int_Unsigned_Less_Than_Or_Equal_Const instruction")
                ]),

            StackInstructionKind.Int_Greater_Than_Or_Equal_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for IntGreaterThanOrEqualConst instruction")
                ]),

            StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for Int_Unsigned_Greater_Than_Or_Equal_Const instruction")
                ]),

            StackInstructionKind.Jump_If_Equal_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal
                    ?.Evaluate()
                    ?? throw new Exception(
                        "Missing Literal for Jump_If_Equal_Const instruction")),
                RenderJumpOffset(
                    instruction.JumpOffset
                    ?? throw new Exception("Missing JumpOffset for Jump_If_Equal_Const instruction"),
                    instructionIndex)
                ]),

            StackInstructionKind.Jump_If_Length_Equal_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for Jump_If_Length_Equal_Const instruction"),
                RenderJumpOffset(
                    instruction.JumpOffset
                    ?? throw new Exception("Missing JumpOffset for Jump_If_Length_Equal_Const instruction"),
                    instructionIndex)
                ]),

            StackInstructionKind.Jump_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderJumpOffset(
                    instruction.JumpOffset
                    ?? throw new Exception("Missing JumpOffset for JumpConst instruction"),
                    instructionIndex)
                ]),

            StackInstructionKind.Return =>
            instruction.TakeCount is { } returnCount
            ?
            InstructionDisplay.WithoutDetailLines([returnCount.ToString(CultureInfo.InvariantCulture)])
            :
            InstructionDisplay.NoDetails,

            StackInstructionKind.Eval_Multi =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.TakeCount?.ToString()
                ?? throw new Exception("Missing TakeCount for Eval_Multi instruction")
                ]),

            StackInstructionKind.Eval_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal
                    ?.Evaluate()
                    ?? throw new Exception(
                        "Missing Literal for EvalConst instruction"))
                ]),

            StackInstructionKind.Invoke_StackFrame_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                (renderExpression ?? RenderInvocationExpression)(
                    instruction.OptimizedInvocation?.Expression
                    ?? throw new Exception(
                        "Missing OptimizedInvocation for Invoke_StackFrame_Const instruction")),
                instruction.TakeCount?.ToString()
                ?? throw new Exception(
                    "Missing TakeCount for Invoke_StackFrame_Const instruction")
                ]),

            StackInstructionKind.Int_Add_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for IntAddConst instruction")
                ]),

            StackInstructionKind.Int_Unsigned_Add_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for IntUnsignedAddConst instruction")
                ]),

            StackInstructionKind.Int_Mul_Const_Add_Binary =>
            instruction.IntegerLiteral == BigInteger.MinusOne
            ?
            InstructionDisplay.NoDetails
            :
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for IntMulConstAddBinary instruction")
                ]),

            StackInstructionKind.Int_Mul_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception(
                    "Missing IntegerLiteral for IntMulConst instruction")
                ]),

            StackInstructionKind.Bit_And_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal
                    ?.Evaluate()
                    ?? throw new Exception(
                        "Missing Literal for BitAndConst instruction"))
                ]),

            StackInstructionKind.Bit_Or_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal
                    ?.Evaluate()
                    ?? throw new Exception(
                        "Missing Literal for BitOrConst instruction"))
                ]),

            StackInstructionKind.Bit_Shift_Left_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.ShiftCount?.ToString()
                ?? throw new Exception(
                    "Missing ShiftCount for BitShiftLeftConst instruction")
                ]),

            StackInstructionKind.Bit_Shift_Right_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                instruction.ShiftCount?.ToString()
                ?? throw new Exception(
                    "Missing ShiftCount for BitShiftRightConst instruction")
                ]),

            StackInstructionKind.Equal_Any_Const or StackInstructionKind.Slice_Skip_Var_Equal_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal
                    ?.Evaluate()
                    ??
                    throw new Exception($"Missing Literal for {instruction.Kind} instruction"))
                ]),

            StackInstructionKind.Slice_Skip_Var_Equal_Any_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal?.Evaluate()
                    ?? throw new Exception("Missing Literal for Slice_Skip_Var_Equal_Any_Const instruction")),
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception("Missing IntegerLiteral for Slice_Skip_Var_Equal_Any_Const instruction")
                ]),

            StackInstructionKind.Scan_Slice_While_Clamped_Const or StackInstructionKind.Scan_Slice_Until_Clamped_Const or
            StackInstructionKind.Scan_Slice_While_Const or StackInstructionKind.Scan_Slice_Until_Const =>
            InstructionDisplay.WithoutDetailLines(
                [
                literalDisplayString(
                    instruction.Literal?.Evaluate()
                    ?? throw new Exception($"Missing Literal for {instruction.Kind} instruction")),
                instruction.SkipCount?.ToString(CultureInfo.InvariantCulture)
                ?? throw new Exception($"Missing scan step for {instruction.Kind} instruction")
                ]),

            StackInstructionKind.List_Find when instruction.Find is { } find =>
            InstructionDisplay.WithoutDetailLines(
                [
                    find.Reverse ? "reverse" : "forward",
                    $"{find.CaptureCount.ToString(CultureInfo.InvariantCulture)} captures",
                    find.IncludeIndex ? "item and index" : "item",
                    literalDisplayString(ExpressionEncoding.EncodeExpressionAsValue(find.Predicate)),
                    RenderJumpOffset(
                        instruction.JumpOffset ?? throw new FormatException("Missing match jump for List_Find."),
                        instructionIndex)
                ]),

            StackInstructionKind.List_Cursor_Init when instruction.Cursor is { } cursor =>
            InstructionDisplay.WithoutDetailLines(
                [cursor.Id.ToString(CultureInfo.InvariantCulture), cursor.Reverse ? "reverse" : "forward"]),

            StackInstructionKind.List_Cursor_Next when instruction.Cursor is { } cursor =>
            InstructionDisplay.WithoutDetailLines(
                [
                    cursor.Id.ToString(CultureInfo.InvariantCulture),
                    cursor.Projection is { } field ? "field " + field.ToString(CultureInfo.InvariantCulture) : "item",
                    RenderJumpOffset(
                        instruction.JumpOffset ??
                        throw new FormatException("Missing exhausted jump for List_Cursor_Next."),
                        instructionIndex)
                ]),

            StackInstructionKind.List_Cursor_Index when instruction.Cursor is { } cursor =>
            InstructionDisplay.WithoutDetailLines([cursor.Id.ToString(CultureInfo.InvariantCulture)]),

            var word when word.IsWordInstruction() =>
            InstructionDisplay.WithoutDetailLines(
                [
                    instruction.WordWidth?.ToString(CultureInfo.InvariantCulture) ??
                    throw new FormatException($"Missing width for {word}."),
                    .. (instruction.IntegerLiteral is { } bits
                    ?
                    new[] { RenderIntegerLiteral(bits, literalDisplayString) }
                    :
                    []),
                    .. (instruction.JumpOffset is { } invalid
                    ?
                    new[] { RenderJumpOffset(invalid, instructionIndex) }
                    :
                    [])
                ]),

            StackInstructionKind.Switch_Jump_If_Equal_Const
            or StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const =>
            Render_Switch_Jump_If_Equal_Const_Details(instruction, literalDisplayString, instructionIndex),

            StackInstructionKind.Select_Value_Const =>
            new InstructionDisplay(
                Arguments:
                [
                (instruction.ValueMap ?? throw new Exception("Missing ValueMap for Select_Value_Const")).Count
                .ToString(CultureInfo.InvariantCulture),
                instruction.Literal is { } fallback
                ?
                "fallback " + literalDisplayString(fallback.Evaluate())
                :
                "fallback jump " +
                RenderJumpOffset(
                    instruction.JumpOffset ?? throw new Exception("Missing fallback for Select_Value_Const"),
                    instructionIndex)
                ],
                DetailLines:
                [
                "map " +
                literalDisplayString(
                    StackInstructionMetadataEncoding.EncodeValueMap(instruction.ValueMap!))
                ]),

            var otherKind =>
            throw new NotImplementedException("Unknown StackInstructionKind: " + otherKind)
        };

    private static InstructionDisplay RenderMixedList(
        StackInstruction instruction,
        Func<PineValue, string> literalDisplayString)
    {
        var literals =
            instruction.Literal?.ListItemsOrNull() ??
            throw new InvalidOperationException("Missing list literals.");

        var slots =
            instruction.Slots?.Inputs ??
            throw new InvalidOperationException("Missing list input slots.");

        var details = new string[slots.Length + literals.Count];
        var literalIndex = 0;
        var inputIndex = 0;

        for (var index = 0; index < details.Length; ++index)
        {
            details[index] =
                literalIndex < literals.Count && instruction.LiteralItemIndices[literalIndex] == index
                ?
                literalDisplayString(literals[literalIndex++].Evaluate())
                :
                "s" + slots[inputIndex++].ToString(CultureInfo.InvariantCulture);
        }

        return new([details.Length.ToString(CultureInfo.InvariantCulture)], details);
    }

    private static InstructionDisplay Render_Build_List_With_Prefix_Details(
        StackInstruction instruction,
        Func<PineValue, string> literalDisplayString,
        Action<PineValue>? observeValue)
    {
        var prefixItems =
            instruction.Literal
            ?.ListItemsOrNull()
            ??
            throw new Exception(
                "Literal for BuildListWithPrefix instruction has no direct list representation");

        var prefix = prefixItems.Select(item => item.Evaluate()).ToArray();
        var prefixValue = PineValue.List(prefix);
        observeValue?.Invoke(prefixValue);

        var takeCount =
            instruction.TakeCount
            ?? throw new Exception("Missing TakeCount for BuildListWithPrefix instruction");

        return
            new InstructionDisplay(
                Arguments:
                [
                prefix.Length.ToString(),
                takeCount.ToString()
                ],
                DetailLines:
                prefix.Length <= 8
                ?
                [.. prefix.Select(literalDisplayString)]
                :
                [literalDisplayString(prefixValue)]);
    }

    private static InstructionDisplay Render_Switch_Jump_If_Equal_Const_Details(
        StackInstruction instruction,
        Func<PineValue, string> literalDisplayString,
        int? instructionIndex)
    {
        var cases = EnumerateSwitchCases(instruction).ToArray();

        var arguments =
            instruction.Kind is StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const
            ?
            new[]
            {
                cases.Length.ToString(CultureInfo.InvariantCulture),
                RenderIntegerLiteral(instruction.IntegerLiteral, literalDisplayString)
                ?? throw new Exception("Missing skip count multiplier for slice switch instruction")
            }
            :
            [cases.Length.ToString(CultureInfo.InvariantCulture)];

        if (cases.Length > MaxInlineSwitchCases)
        {
            var casesValue =
                instruction.Kind is StackInstructionKind.Switch_Jump_If_Equal_Const
                ?
                StackInstructionMetadataEncoding.EncodeJumpTable(cases)
                :
                StackInstructionMetadataEncoding.EncodeSwitchCases(cases);

            return
                new(
                    Arguments: arguments,
                    DetailLines: ["cases " + literalDisplayString(casesValue)]);
        }

        var entriesOrdered =
            cases.Select(item => (Literal: literalDisplayString(item.Key), JumpOffset: item.Value))
            .OrderBy(item => item.JumpOffset)
            .ThenBy(item => item.Literal, StringComparer.Ordinal)
            .ToArray();

        var detailLines = new string[entriesOrdered.Length];

        for (var i = 0; i < entriesOrdered.Length; i++)
        {
            var item = entriesOrdered[i];
            var jump = RenderJumpOffset(item.JumpOffset, instructionIndex);

            detailLines[i] =
                "case " + item.Literal + ": jump " +
                (instructionIndex.HasValue ? "(" + jump + ")" : jump);
        }

        return
            new InstructionDisplay(
                Arguments: arguments,
                DetailLines:
                detailLines);
    }

    internal static IEnumerable<KeyValuePair<PineValue, int>> EnumerateSwitchCases(
        StackInstruction instruction)
    {
        if (instruction.Kind is StackInstructionKind.Switch_Jump_If_Equal_Const)
        {
            return
                instruction.SwitchJumpTable
                ?? throw new Exception("Missing SwitchJumpTable for exact switch instruction");
        }

        if (instruction.Kind is StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const)
        {
            if (instruction.SliceSwitchCases.IsDefault)
                throw new Exception("Missing SliceSwitchCases for slice switch instruction");

            return
                instruction.SliceSwitchCases.Select(
                    switchCase =>
                    new KeyValuePair<PineValue, int>(
                        switchCase.Literal,
                        switchCase.JumpOffset));
        }

        throw new ArgumentException(
            "Instruction is not a switch instruction.",
            nameof(instruction));
    }
}
