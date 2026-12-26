using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Tests.Elm.ElmCompilerInDotnet.PrecompiledLeaves;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using Xunit;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.ApplicationTests;

public partial class ElmParserFileTests
{
    [Fact(Explicit = true)]
    public void Record_full_module_parse_instruction_stream()
    {
        var output =
            Environment.GetEnvironmentVariable("PINE_PARSEFILE_VM_TRACE_OUTPUT")
            ?? throw new InvalidOperationException("Set PINE_PARSEFILE_VM_TRACE_OUTPUT to an absolute output path.");

        if (!Path.IsPathFullyQualified(output))
            throw new ArgumentException("The trace output path must be absolute.");

        var revision = Environment.GetEnvironmentVariable("PINE_PARSEFILE_VM_TRACE_REVISION");
        const string module = ElmSyntaxConcreteParserPrecompiledLeavesEffectivenessTests.ParsedModuleText;
        var parseCache = new PineVMParseCache();

        var parser =
            FunctionRecord.ParseFunctionRecordTagged(GetParserFunction("parseFile"), parseCache)
            .Extract(error => throw new InvalidOperationException(error));

        var (expression, environment) =
            ElmInteractiveEnvironment.ApplyFunctionArgumentsForEvalExpr(
                parser,
                [ElmValueEncoding.StringAsPineValue(module)])
            .Extract(error => throw new InvalidOperationException(error));

        var trace = new List<ExecutedStackInstruction>();

        var vm =
            ElmCompilerTestHelper.PineVMForProfiling(
                _ => { },
                enableTailRecursionOptimization: true,
                reportExecutedStackInstruction: (in step) => trace.Add(step));

        var report =
            vm.EvaluateExpressionOnCustomStack(
                expression,
                environment,
                ElmCompilerTestHelper.DefaultTestEvaluationConfig)
            .Extract(error => throw new InvalidOperationException(error.ToString()));

        var parsed =
            ElmValueEncoding.PineValueAsElmValue(report.ReturnValue.Evaluate(), null, null)
            .Extract(error => throw new InvalidOperationException(error));

        parsed.Should().BeOfType<ElmValue.ElmTag>().Which.TagName.Should().Be("Ok");
        ((long)trace.Count).Should().Be(report.PhysicalDispatchCount);

        trace.Select(step => step.InstructionIndex).Should().Equal(
            Enumerable.Range(0, trace.Count).Select(i => (long)i));

        ((long)trace.Select(step => step.FrameIndex).Distinct().Count()).Should().Be(report.FrameCount);

        var names = NamesFromCompiledEnv.FromCompiledEnvironment(s_env.Value, parseCache, _ => false);
        using var writer = new StreamWriter(output) { NewLine = "\n" };
        WriteModuleParseTrace(writer, revision, module, report, trace, names);
    }

    private sealed record TraceProgram(int Id, ExpressionIdentity Identity, Dictionary<int, string> InstructionDisplays);

    private static void WriteModuleParseTrace(
        TextWriter writer,
        string? revision,
        string module,
        EvaluationReport report,
        IReadOnlyList<ExecutedStackInstruction> trace,
        NamesFromCompiledEnv names)
    {
        var programs = new Dictionary<StackFrameInstructions, TraceProgram>(ReferenceEqualityComparer.Instance);

        foreach (var step in trace)
        {
            var frame = step.FrameInstructions ?? throw new InvalidOperationException("Missing executed frame.");

            if (!programs.ContainsKey(frame))
                programs.Add(frame, new(programs.Count, step.Identity, []));
        }

        writer.WriteLine("# Sequential IR execution trace v2: ElmSyntax.Concrete.Parser.FromString.parseFile");
        writer.WriteLine("# Compiler revision: " + (revision ?? "not supplied"));

        writer.WriteLine(
            "# Input: LeafExercise (ElmSyntaxConcreteParserPrecompiledLeavesEffectivenessTests.ParsedModuleText).");

        writer.WriteLine(
            "# Saturated entry; source passed as a runtime argument. Tail recursion optimization enabled.");

        writer.WriteLine("# Native leaves and evaluation-result caching disabled. Parser returned Ok.");
        writer.WriteLine("# One row per physical VM dispatch, in execution order. Repeated dispatches are not elided.");
        writer.WriteLine("# code groups the same compiled frame; frame identifies a particular activation.");

        writer.WriteLine(
            "# next_pc is the next dispatch's PC within the same activation, or '-' on a frame transition.");

        writer.WriteLine("# Inputs and outputs are slot indices in operand order, relative to the opcode's bank.");
        writer.WriteLine("# base_work is the fixed logical weight (may be zero); work inside scans is in the totals.");
        writer.WriteLine("# Literals are summarized by the instruction renderer; detail lines are joined with ' | '.");
        writer.WriteLine("# Source (no trailing LF):");

        foreach (var line in module.Split('\n'))
            writer.WriteLine(line.Length is 0 ? "#" : "#   " + line);

        writer.WriteLine("# Counters:");

        foreach (var line in EvalWorkCountersFormatting.FormatCounts(report).Split('\n'))
            writer.WriteLine("#   " + line);

        writer.WriteLine("# Programs (one per compiled frame, in order of first dispatch):");

        writer.WriteLine(
            "# code\texpression_hash\tconstraint_hash\tinstructions\tref_slots\tlocal_slots\targ_slots\tlogical_slots\tword_slots\tdeclarations");

        foreach (var (frame, program) in programs)
        {
            var constraint = frame.TrackEnvConstraint ?? PineValueClass.Empty;
            var declarations = names.NamesForDecl(program.Identity.EncodedValue, constraint);

            writer.WriteLine(
                FormattableString.Invariant(
                    $"# {program.Id}\t{program.Identity.HashBase16}\t{frame.TrackEnvConstraint?.HashBase16 ?? "-"}\t{frame.Code.Length}\t{frame.SlotCount}\t{frame.LocalSlotCount}\t{frame.Parameters.ParamsPaths.Count}\t{frame.LogicalSlotCount}\t{frame.WordSlotCount}\t{(declarations is null ? "-" : string.Join(',', declarations.Select(name => name.FullName)))}"));
        }

        writer.WriteLine(
            "# dispatch\tframe\tdepth\tcode\tpc\tnext_pc\tbase_work\topcode\tinputs\toutputs\tinstruction");

        for (var index = 0; index < trace.Count; ++index)
        {
            var step = trace[index];
            var frame = step.FrameInstructions ?? throw new InvalidOperationException("Missing executed frame.");
            var program = programs[frame];
            var slots = step.Instruction.Slots ?? throw new InvalidOperationException("Missing instruction operands.");

            var nextPc =
                index + 1 < trace.Count && trace[index + 1].FrameIndex == step.FrameIndex
                ?
                FormattableString.Invariant($"{trace[index + 1].InstructionPointer}")
                :
                "-";

            if (!program.InstructionDisplays.TryGetValue(step.InstructionPointer, out var instruction))
            {
                instruction =
                    StackInstruction.RenderInstructionDisplay(
                        step.Instruction,
                        literal => StackInstructionTraceRenderer.RenderLiteral(
                            literal,
                            null,
                            null,
                            invariantNumbers: true),
                        instructionIndex: step.InstructionPointer)
                    .Replace("\n  ", " | ", StringComparison.Ordinal)
                    .Replace("\n", "\\n", StringComparison.Ordinal)
                    .Replace("\r", "\\r", StringComparison.Ordinal)
                    .Replace("\t", "\\t", StringComparison.Ordinal);

                program.InstructionDisplays.Add(step.InstructionPointer, instruction);
            }

            writer.WriteLine(
                FormattableString.Invariant(
                    $"{step.InstructionIndex}\t{step.FrameIndex}\t{step.StackFrameDepth}\t{program.Id}\t{step.InstructionPointer}\t{nextPc}\t{slots.Work}\t{step.Instruction.Kind}\t{string.Join(',', slots.Inputs)}\t{string.Join(',', slots.Outputs)}\t{instruction}"));
        }
    }
}
