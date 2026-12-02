using Pine.Core.IO;
using System;
using System.IO;
using System.Linq;
using System.Net.Http.Headers;
using System.Text.Json;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

/// <summary>One upload and its origin; multiple uploads can reference the same stored bytes.</summary>
internal sealed record AgentAttachmentResponse(
    Guid Id, string Hash, long Length, string MediaType, string? OriginalFilename,
    string Source, Guid? SessionId, DateTimeOffset UploadedAt);

internal interface IAgentAttachments
{
    Task<AgentAttachmentResponse> UploadAsync(
        Stream content, string? mediaType, string? originalFilename, string? source, Guid? sessionId, CancellationToken token);

    AgentAttachmentResponse? Find(Guid id);

    AgentAttachmentResponse[] List(Guid? sessionId, bool? globalOnly, string? source, CancellationToken token);

    Stream Open(AgentAttachmentResponse attachment);
}

internal sealed class AgentAttachments(string directory, PineObjectStore objects) : IAgentAttachments
{
    internal const int UploadLimit = 8 * 1024 * 1024;

    internal const int TaskAttachmentLimit = 8;

    public async Task<AgentAttachmentResponse> UploadAsync(
        Stream content, string? mediaType, string? originalFilename, string? source, Guid? sessionId, CancellationToken token)
    {
        ValidateSource(source);

        if (originalFilename is not null &&
            (originalFilename.Length > 255 || originalFilename is "" or "." or ".." ||
            originalFilename.Any(character => char.IsControl(character) || character is '/' or '\\')))
        {
            throw new ArgumentException("Supply an original filename, not a path, or omit it.");
        }

        if (!MediaTypeHeaderValue.TryParse(mediaType ?? "application/octet-stream", out var type) ||
            type.MediaType is not { } parsed || parsed.Contains('*'))
        {
            throw new ArgumentException("Invalid attachment media type.");
        }

        var stored = await objects.StoreAsync(content, token, UploadLimit);
        var id = Guid.NewGuid();

        var attachment =
            new AgentAttachmentResponse(
                id,
                stored.Hash,
                stored.Length,
                parsed.ToLowerInvariant(),
                originalFilename,
                source ?? "upload",
                sessionId,
                DateTimeOffset.UtcNow);

        Directory.CreateDirectory(directory);

        AtomicFile.WriteAllBytes(
            PathFor(id),
            JsonSerializer.SerializeToUtf8Bytes(attachment, AgentJournal.Json),
            token);

        return attachment;
    }

    public AgentAttachmentResponse? Find(Guid id)
    {
        try 
        {
            return Read(PathFor(id));
        }
        catch (FileNotFoundException) 
        {
            return null;
        }
        catch (DirectoryNotFoundException) 
        {
            return null;
        }
    }

    public AgentAttachmentResponse[] List(Guid? sessionId, bool? globalOnly, string? source, CancellationToken token)
    {
        ValidateSource(source);

        if (sessionId is not null && globalOnly == true)
            throw new ArgumentException("Filter by session or global uploads, not both.");

        if (!Directory.Exists(directory))
            return [];

        return
            [
            .. Directory.EnumerateFiles(directory, "*.json").Select(
                path =>
                {
                    token.ThrowIfCancellationRequested();
                    return Read(path);
                }).Where(
                upload =>
                (sessionId is null || upload.SessionId == sessionId) &&
                (globalOnly != true || upload.SessionId is null) &&
                (source is null || upload.Source == source))
            .OrderByDescending(upload => upload.UploadedAt).ThenBy(upload => upload.Id)
            ];
    }

    public Stream Open(AgentAttachmentResponse attachment) => objects.OpenRead(attachment.Hash);

    private static void ValidateSource(string? source)
    {
        if (source is not (null or "upload" or "drop" or "paste"))
            throw new ArgumentException("Attachment source must be upload, drop, or paste.");
    }

    private string PathFor(Guid id) => Path.Combine(directory, id.ToString("N") + ".json");

    private static AgentAttachmentResponse Read(string path) =>
        JsonSerializer.Deserialize<AgentAttachmentResponse>(File.ReadAllBytes(path), AgentJournal.Json)
        ?? throw new InvalidDataException("Invalid attachment metadata.");
}
