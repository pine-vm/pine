using Pine.Core.Files;
using Pine.Core.Functional;
using System;

namespace ElmTime.ElmInteractive;

public interface IInteractiveSession : IDisposable
{
    Result<string, SubmissionResponse> Submit(string submission);

    static IInteractiveSession Create(FileTree? appCodeTree) => new InteractiveSessionSyntax(appCodeTree);

    public record SubmissionResponse(string DisplayText);
}
