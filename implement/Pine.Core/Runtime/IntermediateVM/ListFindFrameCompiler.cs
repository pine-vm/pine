using Pine.Core.CodeAnalysis;
using Pine.Core.CodeGen.Pine;
using Pine.Core.Internal;
using System.Collections.Generic;

namespace Pine.Core.Runtime.IntermediateVM;

internal static class ListFindFrameCompiler
{
    internal static StackFrameInstructions Compile(
        ListFindExpressionTemplate.Search search,
        StaticFunctionInterface parameters,
        PineValueClass? constraint)
    {
        // The template's parameter paths are [1] (key) and [2] (original list).
        const int keySlot = 0;
        const int sourceSlot = 1;
        const int itemSlot = 2;
        const int indexSlot = 3;
        const int resultSlot = 0;

        var code =
            new List<StackInstruction>
            {
                StackInstruction.List_Find(
                    ListFindExpressionTemplate.Predicate(search.FieldIndex),
                    captureCount: 1,
                    foundJumpOffset: 3,
                    search.Reverse,
                    search.IncludeIndex)
                with
                { Slots = new([sourceSlot, keySlot], search.IncludeIndex ? [itemSlot, indexSlot] : [itemSlot]) },

                new(StackInstructionKind.Load_Literal, Literal: PineValueInProcess.CreateFullyRepresented(search.Miss))
                {
                    Slots = new([], [resultSlot])
                },

                StackInstruction.Return with { Slots = new([resultSlot], []) }
            };

        if (search.IncludeIndex)
            code.Add(StackInstruction.Build_List(2) with { Slots = new([itemSlot, indexSlot], [itemSlot], Builds: 1) });

        code.Add(
            StackInstruction.Build_List_With_Prefix(search.HitPrefix, 1)
            with
            { Slots = new([itemSlot], [resultSlot]) });

        code.Add(StackInstruction.Return with { Slots = new([resultSlot], []) });

        var slots = search.IncludeIndex ? 4 : 3;
        return new(parameters, code, slots, localSlotCount: 2, logicalSlotCount: slots, constraint);
    }
}
