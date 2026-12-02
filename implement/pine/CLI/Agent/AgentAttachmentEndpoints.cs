using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Http;
using Microsoft.AspNetCore.Http.HttpResults;
using Microsoft.AspNetCore.Mvc;
using Microsoft.AspNetCore.Routing;
using Pine.Core.IO;
using System;
using System.Threading;
using System.Threading.Tasks;

namespace Pine.CLI.Agent;

internal static class AgentAttachmentEndpoints
{
    public static void MapAttachments(this WebApplication app)
    {
        var group = app.MapGroup("/api/attachments");

        group.MapPost(
            "/",
            async Task<Results<Created<AgentAttachmentResponse>, ProblemHttpResult>> (
            HttpRequest request, string? originalFilename, Guid? sessionId, string? source,
            IAgentAttachments attachments, IAgentSessions sessions, CancellationToken token) =>
            {
                if (sessionId is { } id && !sessions.Exists(id))
                {

                    return
                        TypedResults.Problem(title: "The attachment's origin session does not exist.", statusCode: 404);
                }

                if (request.ContentLength > AgentAttachments.UploadLimit)
                    return TooLarge();

                try
                {
                    var attachment =
                        await attachments.UploadAsync(
                            request.Body,
                            request.ContentType,
                            originalFilename,
                            source,
                            sessionId,
                            token);

                    return TypedResults.Created($"/api/attachments/{attachment.Id}", attachment);
                }
                catch (Exception error) when (error is PineObjectStore.ObjectTooLargeException or
                BadHttpRequestException { StatusCode: StatusCodes.Status413PayloadTooLarge })
                {
                    return TooLarge();
                }
                catch (ArgumentException error)
                {
                    return TypedResults.Problem(title: error.Message, statusCode: 400);
                }
            }).WithMetadata(new RequestSizeLimitAttribute(AgentAttachments.UploadLimit))
            .WithSummary("Store binary attachment content and record its upload origin");

        group.MapGet(
            "/",
            Results<Ok<AgentAttachmentResponse[]>, ProblemHttpResult> (
            Guid? sessionId, bool? globalOnly, string? source, IAgentAttachments attachments, CancellationToken token) =>
            {
                try 
                {
                    return TypedResults.Ok(attachments.List(sessionId, globalOnly, source, token));
                }
                catch (ArgumentException error) 
                {
                    return TypedResults.Problem(title: error.Message, statusCode: 400);
                }
            }).WithSummary("List attachment metadata, optionally filtered by upload origin");

        group.MapGet(
            "/{id:guid}",
            Results<Ok<AgentAttachmentResponse>, NotFound> (
            Guid id, IAgentAttachments attachments, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();
                return attachments.Find(id) is { } attachment ? TypedResults.Ok(attachment) : TypedResults.NotFound();
            }).WithSummary("Read attachment metadata");

        group.MapGet(
            "/{id:guid}/content",
            Results<FileStreamHttpResult, NotFound> (
            Guid id, IAgentAttachments attachments, CancellationToken token) =>
            {
                token.ThrowIfCancellationRequested();

                return
                    attachments.Find(id) is { } attachment
                    ?
                    TypedResults.File(
                        attachments.Open(attachment),
                        "application/octet-stream",
                        attachment.OriginalFilename ?? id.ToString("N"),
                        enableRangeProcessing: true)
                    :
                    TypedResults.NotFound();
            }).WithSummary("Download the original attachment bytes");
    }

    private static ProblemHttpResult TooLarge() =>
        TypedResults.Problem(title: "Attachments cannot exceed 8 MiB.", statusCode: 413);
}
