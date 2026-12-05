using Pine.Core.Runtime.IntermediateVM;
using System.Collections.Generic;

namespace Pine.Core.DotNet;

/// <summary>Native block order with contiguous lexical regions for dominance-proven loops.</summary>
internal sealed record PineCSharpLoopLayout(
    IReadOnlyList<PineBasicBlock> Blocks,
    IReadOnlyDictionary<PineBlockId, PineBlockId>? LastBlocks)
{
    public static PineCSharpLoopLayout Plan(
        PineCSharpFunctionPlan function,
        PineControlFlowLoopAnalysis analysis,
        PineBlockId? repeatingEntry)
    {
        var original = function.LayoutBlocks;

        if (analysis.Loops.IsEmpty)
        {
            return
                new(
                    original,
                    repeatingEntry is { } entry && original[0].Id == entry
                    ?
                    new Dictionary<PineBlockId, PineBlockId> { [entry] = original[^1].Id }
                    :
                    null);
        }

        var levels = new Dictionary<PineBlockId, PineControlFlowLoop>();
        var loops = new Dictionary<PineBlockId, PineControlFlowLoop>();
        var available = new HashSet<PineBlockId>();

        foreach (var block in original)
            available.Add(block.Id);

        foreach (var loop in analysis.Loops)
        {
            if (loop.Header == repeatingEntry || !available.Contains(loop.Header))
                continue;

            loops.Add(loop.Header, loop);

            foreach (var member in loop.Blocks)
            {
                if (!levels.TryGetValue(member, out var containing) || loop.Blocks.Length < containing.Blocks.Length)
                    levels[member] = loop;
            }
        }

        var children = new Dictionary<PineBlockId, List<PineBasicBlock>>();

        foreach (var loop in loops.Values)
            children.Add(loop.Header, []);

        var top = new List<PineBasicBlock>();

        foreach (var block in original)
        {
            var container =
                loops.TryGetValue(block.Id, out var loop)
                ?
                loop.ParentHeader
                :
                levels.GetValueOrDefault(block.Id)?.Header;

            while (container is { } parent && !children.ContainsKey(parent))
            {
                container =
                    levels.TryGetValue(parent, out var containing) && containing.Header != parent
                    ?
                    containing.Header
                    :
                    null;
            }

            if (container is { } header)
                children[header].Add(block);

            else
                top.Add(block);
        }

        var ordered = new List<PineBasicBlock>(original.Count);
        var ends = new Dictionary<PineBlockId, PineBlockId>();

        Add(top);

        if (repeatingEntry is { } repeating && ordered[0].Id == repeating)
            ends.Add(repeating, ordered[^1].Id);

        return new(ordered, ends);

        void Add(List<PineBasicBlock> level)
        {
            foreach (var block in level)
            {
                ordered.Add(block);

                if (children.TryGetValue(block.Id, out var members))
                {
                    Add(members);
                    ends.Add(block.Id, ordered[^1].Id);
                }
            }
        }
    }
}
