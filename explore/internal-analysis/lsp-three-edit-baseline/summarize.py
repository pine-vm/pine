#!/usr/bin/env python3
"""Sum managed CPU_TIME-labeled intervals in the EventPipe Speedscope exports."""

import argparse
from collections import Counter
import gzip
import json
from pathlib import Path


OWNERS = {
    "test discovery": "ElmTestDiscovery.DiscoverTests",
    "snapshot capture": "CaptureTestingWorkspaceAsync",
    "compiler diagnostics": "ElmCompilerDiagnosticsProvider",
    "language-service scheduler": "ExecuteAttemptAsync",
    "async source preparation (no caller)": "ElmResolvedBuildPreparation+<PrepareSourcesAsync>",
}
PATHS = {
    "filesystem enumeration": "FileSystemWorkspace.EnumerateFiles(",
    "direct test root parsing": "ElmTestDiscovery.Parse(",
    "resolved declaration source preparation": "ElmResolvedBuildPreparation.PrepareDeclarationSources(",
    "C# full module parsing": "ElmSyntaxParser.ParseModuleText",
    "C# parser diagnostics pass": "ElmSyntaxDiagnostics.Parse(",
    "C# tokenizer": "ElmSyntaxParser+Tokenizer.NextToken(",
    "C# CST parser": "ElmSyntaxParser+Parser.ParseFile(",
    "compiler application analysis": "ElmCompiler.AnalyzeApplication(",
    "declaration canonicalization": "Canonicalization.CanonicalizeDeclarations(",
    "canonicalization unit preparation": "Canonicalization.PrepareUnitDeclaration(",
    "canonicalization declaration rewrite": "Canonicalize+Worker.RewriteDeclaration(",
    "test interpreter trampoline": "ElmSyntaxInterpreter.RunTrampoline(",
    "interpreter resolved calls": "ElmSyntaxInterpreter.ApplyResolvedCall(",
    "interpreter cached value replay": "NullaryValueCache.Replay(",
    "VM evaluation": "PineVM.EvaluateInternalExpressionOnCustomStack(",
    "JSON serialization and deserialization": "System.Text.Json",
    "snapshot tree hashing": "LanguageServerTestingService.TreeHashOf(",
}


def intervals(profile, frames):
    if profile["type"] != "evented" or profile["unit"] != "milliseconds":
        raise ValueError("Expected milliseconds in an evented profile")
    stack = []
    start = profile["startValue"]
    for event in profile["events"]:
        elapsed = event["at"] - start
        if elapsed > 0 and stack and stack[-1] == "CPU_TIME":
            yield elapsed, stack[:-1]
        start = event["at"]
        frame = frames[event["frame"]]
        if event["type"] == "O":
            stack.append(frame)
        elif event["type"] != "C" or stack.pop() != frame:
            raise ValueError(f"Unbalanced frame in {profile['name']}")
    if stack:
        raise ValueError(f"Unclosed frames in {profile['name']}")


def summarize(path):
    with gzip.open(path, "rt", encoding="utf-8") as file:
        data = json.load(file)
    frames = [frame["name"] for frame in data["shared"]["frames"]]
    owners, paths, without_poll, polls, threads = (Counter() for _ in range(5))
    for profile in data["profiles"]:
        for duration, stack in intervals(profile, frames):
            names = "\n".join(stack)
            owner = next((name for name, match in OWNERS.items() if match in names), "other")
            owners[owner] += duration
            threads[profile["name"]] += duration
            poll = "PollGCWorker" in names
            if poll:
                polls[owner] += duration
            for name, match in PATHS.items():
                if match in names:
                    paths[owner, name] += duration
                    if not poll:
                        without_poll[owner, name] += duration
    print(f"\n{path}: {sum(owners.values()) / 1000:.3f} sampled managed thread-seconds")
    print("  total (s)   without PollGCWorker (s)    stack")
    for owner, duration in owners.most_common():
        print(f"  {duration / 1000:9.3f}   {(duration - polls[owner]) / 1000:22.3f}    {owner}")
        for (group, name), coverage in paths.most_common():
            if group == owner:
                print(f"  {coverage / 1000:9.3f}   {without_poll[group, name] / 1000:22.3f}      {name}")
    print("  largest thread(s): " + ", ".join(
        f"{name}: {duration / 1000:.3f}s" for name, duration in threads.most_common(3)
    ))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("profiles", type=Path, nargs="+")
    for profile in parser.parse_args().profiles:
        summarize(profile)
