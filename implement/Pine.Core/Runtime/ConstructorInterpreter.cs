using Pine.Core.PineLanguage;

using Value = Pine.Core.Internal.PineValueInProcess;
using Stage = Pine.Core.PineLanguage.ProgramStages.Stage;

namespace Pine.Core.Runtime;

/// <summary>
/// Executes a proved constructor without decoding it. The stage proof establishes
/// purity, not cost. Charge each occurrence, even when two children share code.
/// On exhaustion abandon this bounded, effect-free attempt and use normal dispatch.
/// </summary>
internal partial struct ConstructorInterpreter
{
    private const int NodeLimit = 512;

    private const int DepthLimit = 32;

    private int _usedSlots;

    internal int Nodes { get; private set; }

    internal int Lists { get; private set; }

    internal int Items { get; private set; }

    internal Value? TryEvaluate(PineValue.ListValue code, Value environment) =>
        code.Stages[0] is Stage.Constructor
        ?
        Resolve(Apply(new View(code), 0, DepthLimit), [environment], DepthLimit)
        :
        null;
}
