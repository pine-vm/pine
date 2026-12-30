using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Functional;
using Pine.Core.IO;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime;
using System;
using System.Collections;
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

    internal static Result<string, HttpRequestProperties> BuildOutgoingHttpRequest(FunctionRecord request) =>
        ApplyOutgoingHttpRequestBuilder(
            request,
            variables: ReadProcessEnvironment(),
            vm: ExpressionInterpreter.WithoutEvalCaching(new PineVMParseCache()));

    private static IEnumerable<(string Name, string Value)> ReadProcessEnvironment()
    {
        foreach (DictionaryEntry entry in Environment.GetEnvironmentVariables())
        {
            if (entry is not { Key: string name, Value: string value })
            {
                throw new InvalidOperationException("Expected string environment variable names and values.");
            }

            yield return (name, value);
        }
    }

    internal static Func<Result<string, HttpRequestProperties>> CaptureOutgoingHttpRequestPreview(
        FunctionRecord request)
    {
        // Take the snapshot before the log is read, retaining only names, never values.
        var names = Environment.GetEnvironmentVariables().Keys.Cast<string>().ToArray();

        return
            () =>
            ApplyOutgoingHttpRequestBuilder(
                request,
                variables: names.Select(name => (name, "<redacted>")),
                vm:
                IntermediateVM.SetupVM.Create(
                    evaluationConfigDefault: new(100_000, 100_000, 1_000) { MaterializeResult = true },
                    cacheFileStore: new FileStoreFromConcurrentDictionary()));
    }

    private static Result<string, HttpRequestProperties> ApplyOutgoingHttpRequestBuilder(
        FunctionRecord request,
        IEnumerable<(string Name, string Value)> variables,
        IPineVM vm)
    {
        var environmentVariables =
            ElmValue.ListInstance(
            [
            .. variables.OrderBy(pair => pair.Name, StringComparer.Ordinal)
            .Select(
                pair =>
                ElmValue.TupleInstance(
                    ElmValue.StringInstance(pair.Name),
                    ElmValue.StringInstance(pair.Value)))
            ]);

        var environment =
            ElmValueEncoding.ElmValueAsPineValue(
                new ElmValue.ElmRecord([("environmentVariables", environmentVariables)]));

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
}
