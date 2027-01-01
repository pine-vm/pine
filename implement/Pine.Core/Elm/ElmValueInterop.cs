using Pine.Core.Encodings;
using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System;

namespace Pine.Core.Elm;

/// <summary>
/// Parses common Elm Maybe and Result values.
/// </summary>
public class ElmValueInterop
{
    /// <summary>
    /// Pine-encoded string value for the Elm constructor name "Nothing".
    /// </summary>
    public static readonly PineValue String_Nothing_Value =
        StringEncoding.ValueFromString("Nothing");

    /// <summary>
    /// Pine-encoded string value for the Elm constructor name "Just".
    /// </summary>
    public static readonly PineValue String_Just_Value =
        StringEncoding.ValueFromString("Just");

    /// <summary>
    /// Pine-encoded string value for the Elm constructor name "Err".
    /// </summary>
    public static readonly PineValue String_Err_Value =
        StringEncoding.ValueFromString("Err");

    /// <summary>
    /// Pine-encoded string value for the Elm constructor name "Ok".
    /// </summary>
    public static readonly PineValue String_Ok_Value =
        StringEncoding.ValueFromString("Ok");

    /// <summary>
    /// Parses a Pine value representing an Elm <c>Maybe a</c>.
    /// </summary>
    /// <typeparam name="T">The result type returned by the caller-provided handlers.</typeparam>
    /// <param name="pineValue">The Pine value to parse.</param>
    /// <param name="nothing">Handler invoked when the value is <c>Nothing</c>.</param>
    /// <param name="just">Handler invoked with the contained value when the value is <c>Just x</c>.</param>
    /// <param name="invalid">Handler invoked with an error message when the structure is invalid.</param>
    /// <returns>The value returned by one of the provided handlers.</returns>
    public static T ParseElmMaybeValue<T>(
        PineValue pineValue,
        Func<T> nothing,
        Func<PineValue, T> just,
        Func<string, T> invalid)
    {
        var parseTagResult = ElmValueEncoding.ParseAsTag(pineValue);

        if (parseTagResult.IsErrOrNull() is { } parseTagError)
            return invalid("Failed to parse Elm choice: " + parseTagError);

        if (parseTagResult.IsOkOrNullable() is not { } tag)
            throw new NotImplementedException("Unexpected result type: " + parseTagResult.GetType().FullName);

        if (tag.tagName is "Nothing")
        {
            if (tag.tagArguments.Length is not 0)
                return invalid("Nothing tag arguments does not have 0 elements");

            return nothing();
        }

        if (tag.tagName is "Just")
        {
            if (tag.tagArguments.Length is not 1)
                return invalid("Just tag arguments does not have 1 element");

            return just(tag.tagArguments.Span[0]);
        }

        return invalid("Not tagged with Nothing or Just");
    }

    /// <summary>
    /// Parses a Pine value representing an Elm <c>Result e a</c>.
    /// </summary>
    /// <typeparam name="T">The result type returned by the caller-provided handlers.</typeparam>
    /// <param name="pineValue">The Pine value to parse.</param>
    /// <param name="err">Handler invoked with the contained error value when the value is <c>Err e</c>.</param>
    /// <param name="ok">Handler invoked with the contained value when the value is <c>Ok a</c>.</param>
    /// <param name="invalid">Handler invoked with an error message when the structure is invalid.</param>
    /// <returns>The value returned by one of the provided handlers.</returns>
    public static T ParseElmResultValue<T>(
        PineValue pineValue,
        Func<PineValue, T> err,
        Func<PineValue, T> ok,
        Func<string, T> invalid)
    {
        var parseTagResult = ElmValueEncoding.ParseAsTag(pineValue);

        if (parseTagResult.IsErrOrNull() is { } parseTagError)
            return invalid("Failed to parse Elm choice: " + parseTagError);

        if (parseTagResult.IsOkOrNullable() is not { } tag)
            throw new NotImplementedException("Unexpected result type: " + parseTagResult.GetType().FullName);

        if (tag.tagName is "Err")
        {
            if (tag.tagArguments.Length is not 1)
            {
                return
                    invalid(
                        "Tag 'Err' arguments does not have 1 item, but " +
                        tag.tagArguments.Length);
            }

            return err(tag.tagArguments.Span[0]);
        }

        if (tag.tagName is "Ok")
        {
            if (tag.tagArguments.Length is not 1)
            {
                return
                    invalid(
                        "Tag 'Ok' arguments does not have 1 item, but " +
                        tag.tagArguments.Length);
            }

            return ok(tag.tagArguments.Span[0]);
        }

        return invalid("Not tagged with Err or Ok");
    }


    /// <summary>
    /// Parses an <see cref="ElmValue"/> representing an Elm <c>Result e a</c> into one of the caller-provided handlers.
    /// </summary>
    /// <typeparam name="T">The result type returned by the caller-provided handlers.</typeparam>
    /// <param name="elmValue">The Elm value to parse.</param>
    /// <param name="err">Handler invoked when encountering <c>Err e</c>.</param>
    /// <param name="ok">Handler invoked when encountering <c>Ok a</c>.</param>
    /// <param name="invalid">Handler invoked with an error message when the structure is invalid.</param>
    /// <returns>The value returned by one of the provided handlers.</returns>
    public static T ParseElmValueAsCommonResult<T>(
        ElmValue elmValue,
        Func<ElmValue, T> err,
        Func<ElmValue, T> ok,
        Func<string, T> invalid)
    {
        if (elmValue is not ElmValue.ElmTag resultTag)
        {
            return invalid("Unexpected value type: No tag: " + elmValue.GetType());
        }

        if (resultTag.TagName is "Err")
        {
            if (resultTag.Arguments.Count is not 1)
            {
                return
                    invalid(
                        "Tag arguments does not have 1 item, but " +
                        resultTag.Arguments.Count);
            }

            return err(resultTag.Arguments[0]);
        }

        if (resultTag.TagName is "Ok")
        {
            if (resultTag.Arguments.Count is not 1)
            {
                return
                    invalid(
                        "Tag arguments does not have 1 item, but " +
                        resultTag.Arguments.Count);
            }

            return ok(resultTag.Arguments[0]);
        }

        return invalid("Tag name is neither 'Err' nor 'Ok', but " + resultTag.TagName);
    }
}
