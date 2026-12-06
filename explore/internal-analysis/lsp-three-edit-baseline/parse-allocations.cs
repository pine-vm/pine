using System.Diagnostics;
using System.Reflection;
using System.Runtime.Loader;

if (args.Length != 2)
    throw new ArgumentException("Usage: parse-allocations.cs <Pine.Core.dll> <module.elm>");

var assemblyPath = Path.GetFullPath(args[0]);
var assemblyDirectory = Path.GetDirectoryName(assemblyPath)!;
AssemblyLoadContext.Default.Resolving += (context, name) =>
{
    var dependency = Path.Combine(assemblyDirectory, name.Name + ".dll");
    return File.Exists(dependency) ? context.LoadFromAssemblyPath(dependency) : null;
};

var assembly = Assembly.LoadFrom(assemblyPath);
var source = File.ReadAllText(args[1]);
BindingFlags methodFlags = BindingFlags.Static | BindingFlags.Public | BindingFlags.NonPublic;

var parser = assembly.GetType("Pine.Core.Elm.Syntax.ElmSyntaxParser", throwOnError: true)!;
var diagnostics = assembly.GetType("Pine.Core.Elm.Syntax.ElmSyntaxDiagnostics", throwOnError: true)!;
var parseModule = parser.GetMethod("ParseModuleText", methodFlags)!;
var parseHeader = parser.GetMethod("ParseModuleHeader", methodFlags)!;
var parseDiagnostics = diagnostics.GetMethod("Parse", methodFlags)!;
var lexDiagnostics = diagnostics.GetMethod("Lex", methodFlags)!;
object[] input = [source];

Console.WriteLine($"{args[1]}: {source.Length:N0} UTF-16 code units");
if (parseModule.Invoke(null, input)?.GetType().Name != "Ok")
    throw new InvalidOperationException("The benchmark input did not parse.");

Measure("full module", parseModule);
Measure("module header", parseHeader);
Measure("diagnostics pass", parseDiagnostics);
Measure("diagnostics lexer", lexDiagnostics);

void Measure(string name, MethodInfo method)
{
    const int iterations = 20;

    for (var i = 0; i < 2 * iterations; i++)
        GC.KeepAlive(method.Invoke(null, input));

    var elapsed = new double[7];
    var allocations = new long[elapsed.Length];

    for (var sample = 0; sample < elapsed.Length; sample++)
    {
        var start = Stopwatch.GetTimestamp();
        var before = GC.GetAllocatedBytesForCurrentThread();

        for (var i = 0; i < iterations; i++)
            GC.KeepAlive(method.Invoke(null, input));

        allocations[sample] = (GC.GetAllocatedBytesForCurrentThread() - before) / iterations;
        elapsed[sample] = Stopwatch.GetElapsedTime(start).TotalMilliseconds / iterations;
    }

    Array.Sort(elapsed);
    Array.Sort(allocations);
    Console.WriteLine($"{name}: {elapsed[elapsed.Length / 2]:F2} ms, {allocations[allocations.Length / 2]} B");
}
