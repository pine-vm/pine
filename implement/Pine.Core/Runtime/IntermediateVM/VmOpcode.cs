using System;

namespace Pine.Core.Runtime.IntermediateVM;

/// <summary>
/// Opcodes accepted by the VM. Values match their instruction descriptors for
/// conversion at lowering, assembly, and disassembly.
/// </summary>
internal enum VmOpcode
{
    Length = (int)StackInstructionKind.Length,
    Length_Equal_Const = (int)StackInstructionKind.Length_Equal_Const,
    Concat_Generic = (int)StackInstructionKind.Concat_Generic,
    Concat_Binary = (int)StackInstructionKind.Concat_Binary,
    Prepend_List_Items = (int)StackInstructionKind.Prepend_List_Items,
    Append_List_Items = (int)StackInstructionKind.Append_List_Items,
    Slice_Skip_Var_Take_Var = (int)StackInstructionKind.Slice_Skip_Var_Take_Var,
    Slice_Skip_Var_Take_Const = (int)StackInstructionKind.Slice_Skip_Var_Take_Const,
    Skip_Generic = (int)StackInstructionKind.Skip_Generic,
    Skip_Binary = (int)StackInstructionKind.Skip_Binary,
    Skip_Const = (int)StackInstructionKind.Skip_Const,
    Take_Generic = (int)StackInstructionKind.Take_Generic,
    Take_Binary = (int)StackInstructionKind.Take_Binary,
    Take_Const = (int)StackInstructionKind.Take_Const,
    Take_Last_Const = (int)StackInstructionKind.Take_Last_Const,
    Skip_Head_Binary = (int)StackInstructionKind.Skip_Head_Binary,
    Skip_Head_Const = (int)StackInstructionKind.Skip_Head_Const,
    Head_Generic = (int)StackInstructionKind.Head_Generic,
    Reverse = (int)StackInstructionKind.Reverse,
    Build_List = (int)StackInstructionKind.Build_List,
    Build_List_With_Prefix = (int)StackInstructionKind.Build_List_With_Prefix,
    Equal_Binary = (int)StackInstructionKind.Equal_Binary,
    Not_Equal_Binary = (int)StackInstructionKind.Not_Equal_Binary,
    Equal_Binary_Const = (int)StackInstructionKind.Equal_Binary_Const,
    Not_Equal_Binary_Const = (int)StackInstructionKind.Not_Equal_Binary_Const,
    Equal_Generic = (int)StackInstructionKind.Equal_Generic,
    Is_List_Value = (int)StackInstructionKind.Is_List_Value,
    Is_Blob_Value = (int)StackInstructionKind.Is_Blob_Value,
    Negate = (int)StackInstructionKind.Negate,
    Int_Is_Sorted_Asc_Generic = (int)StackInstructionKind.Int_Is_Sorted_Asc_Generic,
    Int_In_Range_Const = (int)StackInstructionKind.Int_In_Range_Const,
    Int_Unsigned_In_Range_Const = (int)StackInstructionKind.Int_Unsigned_In_Range_Const,
    Int_Less_Than_Binary = (int)StackInstructionKind.Int_Less_Than_Binary,
    Int_Less_Than_Or_Equal_Binary = (int)StackInstructionKind.Int_Less_Than_Or_Equal_Binary,
    Int_Less_Than_Const = (int)StackInstructionKind.Int_Less_Than_Const,
    Int_Less_Than_Or_Equal_Const = (int)StackInstructionKind.Int_Less_Than_Or_Equal_Const,
    Int_Greater_Than_Or_Equal_Const = (int)StackInstructionKind.Int_Greater_Than_Or_Equal_Const,
    Int_Unsigned_Less_Than_Or_Equal_Const = (int)StackInstructionKind.Int_Unsigned_Less_Than_Or_Equal_Const,
    Int_Unsigned_Greater_Than_Or_Equal_Const = (int)StackInstructionKind.Int_Unsigned_Greater_Than_Or_Equal_Const,
    Jump_If_Equal_Const = (int)StackInstructionKind.Jump_If_Equal_Const,
    Jump_If_Length_Equal_Const = (int)StackInstructionKind.Jump_If_Length_Equal_Const,
    Jump_Const = (int)StackInstructionKind.Jump_Const,
    Return = (int)StackInstructionKind.Return,
    Eval_Binary = (int)StackInstructionKind.Eval_Binary,
    Eval_Multi = (int)StackInstructionKind.Eval_Multi,
    Invoke_StackFrame_Const = (int)StackInstructionKind.Invoke_StackFrame_Const,
    Int_Add_Binary = (int)StackInstructionKind.Int_Add_Binary,
    Int_Add_Const = (int)StackInstructionKind.Int_Add_Const,
    Int_Unsigned_Add_Const = (int)StackInstructionKind.Int_Unsigned_Add_Const,
    Int_Add_Generic = (int)StackInstructionKind.Int_Add_Generic,
    Int_Mul_Const_Add_Binary = (int)StackInstructionKind.Int_Mul_Const_Add_Binary,
    Int_Mul_Binary = (int)StackInstructionKind.Int_Mul_Binary,
    Int_Mul_Const = (int)StackInstructionKind.Int_Mul_Const,
    Int_Mul_Generic = (int)StackInstructionKind.Int_Mul_Generic,
    Bit_And_Generic = (int)StackInstructionKind.Bit_And_Generic,
    Bit_And_Binary = (int)StackInstructionKind.Bit_And_Binary,
    Bit_And_Const = (int)StackInstructionKind.Bit_And_Const,
    Bit_Or_Generic = (int)StackInstructionKind.Bit_Or_Generic,
    Bit_Or_Binary = (int)StackInstructionKind.Bit_Or_Binary,
    Bit_Or_Const = (int)StackInstructionKind.Bit_Or_Const,
    Bit_Xor_Generic = (int)StackInstructionKind.Bit_Xor_Generic,
    Bit_Xor_Binary = (int)StackInstructionKind.Bit_Xor_Binary,
    Bit_Not = (int)StackInstructionKind.Bit_Not,
    Bit_Shift_Left_Binary = (int)StackInstructionKind.Bit_Shift_Left_Binary,
    Bit_Shift_Left_Const = (int)StackInstructionKind.Bit_Shift_Left_Const,
    Bit_Shift_Left_Generic = (int)StackInstructionKind.Bit_Shift_Left_Generic,
    Bit_Shift_Right_Binary = (int)StackInstructionKind.Bit_Shift_Right_Binary,
    Bit_Shift_Right_Const = (int)StackInstructionKind.Bit_Shift_Right_Const,
    Bit_Shift_Right_Generic = (int)StackInstructionKind.Bit_Shift_Right_Generic,
    Logical_And_Binary = (int)StackInstructionKind.Logical_And_Binary,
    Blob_Trim_Leading_Zeros = (int)StackInstructionKind.Blob_Trim_Leading_Zeros,
    Slice_Skip_Var_Equal_Const = (int)StackInstructionKind.Slice_Skip_Var_Equal_Const,
    Switch_Jump_If_Equal_Const = (int)StackInstructionKind.Switch_Jump_If_Equal_Const,
    Switch_Jump_If_Slice_Skip_Var_Equal_Const = (int)StackInstructionKind.Switch_Jump_If_Slice_Skip_Var_Equal_Const,
    Eval_Const = (int)StackInstructionKind.Eval_Const,
    Select_Value_Const = (int)StackInstructionKind.Select_Value_Const,
    Report_Malformed_Branch = (int)StackInstructionKind.Report_Malformed_Branch,
    Load_Literals = (int)StackInstructionKind.Load_Literals,
    Load_Literal = (int)StackInstructionKind.Load_Literal,
    Copy_Slots = (int)StackInstructionKind.Copy_Slots,
    Copy_Slot = (int)StackInstructionKind.Copy_Slot,
    Account_Work = (int)StackInstructionKind.Account_Work,
    Clear_Slots = (int)StackInstructionKind.Clear_Slots,
    Merge_Equal = (int)StackInstructionKind.Merge_Equal,
    Build_List_Or_Reuse = (int)StackInstructionKind.Build_List_Or_Reuse,
    Build_List_With_Literals = (int)StackInstructionKind.Build_List_With_Literals,
    List_Map = (int)StackInstructionKind.List_Map,
    Equal_Any_Binary = (int)StackInstructionKind.Equal_Any_Binary,
    Equal_Any_Const = (int)StackInstructionKind.Equal_Any_Const,
    Slice_Skip_Var_Equal_Any_Const = (int)StackInstructionKind.Slice_Skip_Var_Equal_Any_Const,
    List_Distinct_Equal = (int)StackInstructionKind.List_Distinct_Equal,
    List_Set_Index = (int)StackInstructionKind.List_Set_Index,
    Scan_Slice_While_Const = (int)StackInstructionKind.Scan_Slice_While_Const,
    Scan_Slice_Until_Const = (int)StackInstructionKind.Scan_Slice_Until_Const,
}

internal static class VmOpcodeExtensions
{
    internal static VmOpcode? ToVmOpcodeOrNull(this StackInstructionKind kind)
    {
        var opcode = (VmOpcode)kind;
        return Enum.IsDefined(opcode) ? opcode : null;
    }

    internal static StackInstructionKind ToInstructionKind(this VmOpcode opcode) =>
        (StackInstructionKind)opcode;
}
