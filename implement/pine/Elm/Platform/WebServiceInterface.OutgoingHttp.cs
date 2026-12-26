using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Functional;
using Pine.Core.IO;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using System;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Elm.Platform;

public partial class WebServiceInterface
{
    public record OutgoingHttpResponse(
        int StatusCode,
        ReadOnlyMemory<byte>? Body,
        IReadOnlyList<HttpHeader> Headers);

    internal static PineValue EncodeOutgoingHttpResult(Result<string, OutgoingHttpResponse> result) =>
        EncodeResult(
            result,
            encodeErr: error => ElmValueEncoding.ElmValueAsPineValue(ElmValue.StringInstance(error)),
            encodeOk:
            response =>
            ElmValueEncoding.ElmValueAsPineValue(
                new ElmValue.ElmRecord(
                    [
                    ("statusCode", ElmValue.Integer(response.StatusCode)),
                    ("body", EncodeHttpBody(response.Body)),
                    ("headers", new ElmValue.ElmList([.. response.Headers.Select(EncodeHttpHeader)]))
                    ])));

    private static Result<string, Command.SendHttpRequest> ParseSendHttpRequest(
        PineValue value,
        PineVMParseCache parseCache)
    {
        var parsed = ElmValueEncoding.ParsePineValueAsRecordTagged_2025(value);

        if (parsed.IsErr())
        {
            parsed = ElmValueEncoding.ParsePineValueAsRecordTagged(value);
        }

        if (parsed.IsErrOrNull() is { } error)
        {
            return error;
        }

        var fields = parsed.IsOkOrNull() ?? throw new NotImplementedException("Unexpected record parse result.");
        var requestValue = fields.FirstOrDefault(field => field.fieldName is "request").fieldValue;
        var onResponseValue = fields.FirstOrDefault(field => field.fieldName is "onResponse").fieldValue;

        if (requestValue is null || onResponseValue is null)
        {
            return "Expected request and onResponse fields.";
        }

        var request = FunctionRecordValueAndParsed.ParseOrThrow(requestValue, parseCache).Parsed;

        if (request.ParameterCount - request.ArgumentsAlreadyCollected.Length is not 1)
        {
            return "Expected request to take the environment.";
        }

        var onResponse = FunctionRecordValueAndParsed.ParseOrThrow(onResponseValue, parseCache);

        if (onResponse.Parsed.ParameterCount - onResponse.Parsed.ArgumentsAlreadyCollected.Length is not 2)
        {
            return "Expected onResponse to take the HTTP result and app state.";
        }

        return new Command.SendHttpRequest(request, onResponse);
    }

    internal static Result<string, HttpRequestProperties> BuildOutgoingHttpRequest(
        FunctionRecord request,
        IReadOnlyList<string> environmentVariableNames,
        bool redactEnvironment = false)
    {
        var variables = new ElmValue[environmentVariableNames.Count];

        for (var i = 0; i < variables.Length; i++)
        {
            var name = environmentVariableNames[i];

            var value = redactEnvironment ? "<redacted>" : Environment.GetEnvironmentVariable(name);

            if (value is not { Length: > 0 })
            {
                return "Missing environment variable for outgoing HTTP: " + name;
            }

            variables[i] = ElmValue.TupleInstance(ElmValue.StringInstance(name), ElmValue.StringInstance(value));
        }

        var environment =
            ElmValueEncoding.ElmValueAsPineValue(
                new ElmValue.ElmRecord([("environmentVariables", ElmValue.ListInstance(variables))]));

        // The builder's inputs and result may contain credentials. Keep evaluation and decoding off the app caches.
        IPineVM vm;

        if (redactEnvironment)
        {
            // A request builder can take a different branch with the preview environment.
            vm =
                IntermediateVM.SetupVM.Create(
                    evaluationConfigDefault: new(100_000, 100_000, 1_000) { MaterializeResult = true },
                    cacheFileStore: new FileStoreFromConcurrentDictionary());
        }
        else
        {
            vm = DirectInterpreter.WithoutEvalCaching(new PineVMParseCache());
        }

        return
            ElmInteractiveEnvironment.ApplyFunction(vm, request, [environment])
            .MapError(_ => "Outgoing HTTP request builder failed.")
            .AndThen(
                result =>
                ElmValueEncoding.PineValueAsElmValue(result, null, null)
                .AndThen(ParseOutgoingHttpRequest)
                .MapError(_ => "Outgoing HTTP request builder returned an invalid request."));
    }

    private static Result<string, HttpRequestProperties> ParseOutgoingHttpRequest(ElmValue value)
    {
        if (value is not ElmValue.ElmRecord record ||
            record["method"] is not ElmValue.ElmString method ||
            record["uri"] is not ElmValue.ElmString uri)
        {
            return "Expected an HTTP request record with a method and URI.";
        }

        return
            ParseHttpBody(record["body"])
            .AndThen(
                body =>
                ParseHttpHeaders(record["headers"])
                .Map(headers => new HttpRequestProperties(method.Value, uri.Value, body, headers)));
    }

    private static Result<string, IReadOnlyList<string>> ParseHttpRequestEnvironmentVariables(PineValue? value)
    {
        if (value is null)
        {
            return Array.Empty<string>();
        }

        if (value is not PineValue.ListValue list)
        {
            return "Expected httpRequestEnvironmentVariables to be a list.";
        }

        var names = new List<string>();
        var seen = new HashSet<string>(StringComparer.Ordinal);

        foreach (var entry in list.Items.Span)
        {
            if (s_elmCompilerCache.PineValueDecodedAsElmValue(entry).IsOkOrNull() is not ElmValue.ElmString name ||
                name.Value.Length is 0 ||
                name.Value.IndexOfAny(['=', '\0']) >= 0)
            {
                return "Expected valid environment variable names in httpRequestEnvironmentVariables.";
            }

            if (!seen.Add(name.Value))
            {
                return "Duplicate name in httpRequestEnvironmentVariables: " + name.Value;
            }

            names.Add(name.Value);
        }

        return names;
    }
}
