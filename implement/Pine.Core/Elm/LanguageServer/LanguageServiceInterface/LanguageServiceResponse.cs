using Pine.Core.Functional;
using Pine.Core.PineLanguage;
using System.Collections.Generic;
using System.Linq;

namespace Pine.Core.Elm.LanguageServer.LanguageServiceInterface;


/*

type Response
    = WorkspaceSummaryResponse
    | ProvideHoverResponse (List String)
    | ProvideCompletionItemsResponse (List Frontend.MonacoEditor.MonacoCompletionItem)
    | ProvideDefinitionResponse (List LocationInFile)
    | TextDocumentSymbolResponse (List DocumentSymbol)
    | TextDocumentReferencesResponse (List LocationInFile)
    | TextDocumentRenameResponse WorkspaceEdit


 * */

/// <summary>
/// Represents a response from the Elm language service.
/// </summary>
public abstract record Response
{
    /// <summary>
    /// Reports the current workspace summary.
    /// </summary>
    public record WorkspaceSummaryResponse
        : Response;

    /// <summary>
    /// Contains hover information.
    /// </summary>
    public record ProvideHoverResponse(
        IReadOnlyList<string> Strings)
        : Response;

    /// <summary>
    /// Contains completion items.
    /// </summary>
    public record ProvideCompletionItemsResponse(
        IReadOnlyList<MonacoEditor.MonacoCompletionItem> CompletionItems)
        : Response;

    /// <summary>
    /// Contains definition locations.
    /// </summary>
    public record ProvideDefinitionResponse(
        IReadOnlyList<LocationInFile> Locations)
        : Response;

    /// <summary>
    /// Contains document symbols.
    /// </summary>
    public record TextDocumentSymbolResponse(
        IReadOnlyList<DocumentSymbol> Symbols)
        : Response;

    /// <summary>
    /// Contains document reference locations.
    /// </summary>
    public record TextDocumentReferencesResponse(
        IReadOnlyList<LocationInFile> Locations)
        : Response;

    /// <summary>
    /// Contains edits for a symbol rename.
    /// </summary>
    public record TextDocumentRenameResponse(
        WorkspaceEdit WorkspaceEdit)
        : Response;
}

/*

type alias LocationInFile =
    { fileLocation : FileLocation
    , range : Frontend.MonacoEditor.MonacoRange
    }

type FileLocation
    = WorkspaceFileLocation String
    | ElmPackageFileLocation ElmPackageVersionIdentifer (List String)


type ElmPackageVersionIdentifer
    = ElmPackageVersion019Identifer
        -- Package name, like "elm/core"
        String
        -- version tag
        String


 * */

/// <summary>
/// Identifies a range within a file.
/// </summary>
public record LocationInFile(
    FileLocation FileLocation,
    MonacoEditor.MonacoRange Range);

/// <summary>
/// Identifies a file known to the language service.
/// </summary>
public abstract record FileLocation
{
    /// <summary>
    /// Identifies a workspace file.
    /// </summary>
    public record WorkspaceFileLocation(string FilePath)
        : FileLocation
    {
        /// <summary>
        /// Formats the workspace file location.
        /// </summary>
        override public string ToString() =>
            "Workspace: " + FilePath;
    }

    /// <summary>
    /// Identifies a file in an Elm package.
    /// </summary>
    public record ElmPackageFileLocation(
        ElmPackageVersion019Identifer ElmPackageVersionIdentifer,
        IReadOnlyList<string> ModulePath)
        : FileLocation
    {
        /// <summary>
        /// Formats the Elm package file location.
        /// </summary>
        override public string ToString() =>
            "Elm package: " +
            ElmPackageVersionIdentifer.PackageName + "@" +
            ElmPackageVersionIdentifer.VersionTag + "/" +
            string.Join("/", ModulePath);
    }
}

/// <summary>
/// Identifies an Elm 0.19 package version.
/// </summary>
public record ElmPackageVersion019Identifer(
    string PackageName,
    string VersionTag);


/*

type DocumentSymbol
    = DocumentSymbol DocumentSymbolStruct


type alias DocumentSymbolStruct =
    { name : String
    , kind : SymbolKind
    , range : Frontend.MonacoEditor.MonacoRange
    , selectionRange : Frontend.MonacoEditor.MonacoRange
    , children : List DocumentSymbol
    }


type SymbolKind
    = SymbolKind_File
    | SymbolKind_Module
    | SymbolKind_Namespace
    | SymbolKind_Package
    | SymbolKind_Class
    | SymbolKind_Enum
    | SymbolKind_Interface
    | SymbolKind_Function
    | SymbolKind_Constant
    | SymbolKind_String
    | SymbolKind_Number
    | SymbolKind_Boolean
    | SymbolKind_Array
    | SymbolKind_EnumMember
    | SymbolKind_Struct

 * */

/// <summary>
/// Represents a symbol in a document.
/// </summary>
public record DocumentSymbol(
    DocumentSymbolStruct Struct);

/// <summary>
/// Contains document symbol details.
/// </summary>
public record DocumentSymbolStruct(
    string Name,
    SymbolKind Kind,
    MonacoEditor.MonacoRange Range,
    MonacoEditor.MonacoRange SelectionRange,
    IReadOnlyList<DocumentSymbol> Children);

/// <summary>
/// Identifies the kind of a document symbol.
/// </summary>
public enum SymbolKind
{
    /// <summary>
    /// Identifies a file.
    /// </summary>
    File = 1,

    /// <summary>
    /// Identifies a module.
    /// </summary>
    Module = 2,

    /// <summary>
    /// Identifies a namespace.
    /// </summary>
    Namespace = 3,

    /// <summary>
    /// Identifies a package.
    /// </summary>
    Package = 4,

    /// <summary>
    /// Identifies a class.
    /// </summary>
    Class = 5,

    /// <summary>
    /// Identifies an enum.
    /// </summary>
    Enum = 10,

    /// <summary>
    /// Identifies an interface.
    /// </summary>
    Interface = 11,

    /// <summary>
    /// Identifies a function.
    /// </summary>
    Function = 12,

    /// <summary>
    /// Identifies a constant.
    /// </summary>
    Constant = 14,

    /// <summary>
    /// Identifies a string.
    /// </summary>
    String = 15,

    /// <summary>
    /// Identifies a number.
    /// </summary>
    Number = 16,

    /// <summary>
    /// Identifies a Boolean value.
    /// </summary>
    Boolean = 17,

    /// <summary>
    /// Identifies an array.
    /// </summary>
    Array = 18,

    /// <summary>
    /// Identifies an enum member.
    /// </summary>
    EnumMember = 22,

    /// <summary>
    /// Identifies a struct.
    /// </summary>
    Struct = 23
}

/*

type alias WorkspaceEdit =
    List TextDocumentEdit


type alias TextDocumentEdit =
    { filePath : String
    , edits : List TextEdit
    }


type alias TextEdit =
    { range : Frontend.MonacoEditor.MonacoRange
    , newText : String
    }

 * */

/// <summary>
/// Contains edits across workspace documents.
/// </summary>
public record WorkspaceEdit(
    IReadOnlyList<TextDocumentEdit> Edits);

/// <summary>
/// Contains edits for a text document.
/// </summary>
public record TextDocumentEdit(
    string FilePath,
    IReadOnlyList<TextEdit> Edits);

/// <summary>
/// Describes a text replacement.
/// </summary>
public record TextEdit(
    MonacoEditor.MonacoRange Range,
    string NewText);


/// <summary>
/// Decodes language service responses.
/// </summary>
public static class ResponseEncoding
{
    /// <summary>
    /// Decodes a language service response from a Pine value.
    /// </summary>
    public static Result<string, Response> Decode(PineValue pineValue)
    {
        var elmValueResult =
            ElmValueEncoding.PineValueAsElmValue(pineValue, null, null);

        {
            if (elmValueResult.IsErrOrNull() is { } err)
            {
                return "Failed decoding as Elm value: " + err;
            }
        }

        if (elmValueResult.IsOkOrNull() is not { } elmValue)
        {
            throw new System.NotImplementedException("Unexpected result type: " + elmValueResult.GetType());
        }

        if (elmValue is not ElmValue.ElmTag responseTag)
        {
            return "Expected Elm tag, got: " + elmValue.GetType();
        }

        if (responseTag.TagName is "WorkspaceSummaryResponse")
        {
            if (responseTag.Arguments.Count is not 0)
            {
                return
                    "Unexpected response tag arguments count: " +
                    responseTag.Arguments.Count;
            }

            return new Response.WorkspaceSummaryResponse();
        }

        if (responseTag.TagName is "ProvideHoverResponse")
        {
            if (responseTag.Arguments.Count is not 1)
            {
                return
                    "Unexpected response tag arguments count: " +
                    responseTag.Arguments.Count;
            }

            if (responseTag.Arguments[0] is not ElmValue.ElmList responseList)
            {
                return
                    "Unexpected response tag argument type: " +
                    responseTag.Arguments[0].GetType();
            }

            var plainStrings = new string[responseList.Items.Count];

            for (var i = 0; i < responseList.Items.Count; i++)
            {
                if (responseList.Items[i] is not ElmValue.ElmString plainString)
                {
                    return
                        "Unexpected response tag element type: " +
                        responseList.Items[i].GetType();
                }

                plainStrings[i] = plainString.Value;
            }

            return new Response.ProvideHoverResponse(plainStrings);
        }

        if (responseTag.TagName is "ProvideCompletionItemsResponse")
        {
            if (responseTag.Arguments.Count is not 1)
            {
                return
                    "Unexpected response tag arguments count: " +
                    responseTag.Arguments.Count;
            }

            if (responseTag.Arguments[0] is not ElmValue.ElmList responseList)
            {
                return
                    "Unexpected response tag argument type: " +
                    responseTag.Arguments[0].GetType();
            }

            var completionItems = new MonacoEditor.MonacoCompletionItem[responseList.Items.Count];

            for (var i = 0; i < responseList.Items.Count; i++)
            {
                var completionItemResult =
                    MonacoEditor.CompletionItemEncoding.Decode(responseList.Items[i]);

                {
                    if (completionItemResult.IsErrOrNull() is { } err)
                    {
                        return "Failed decoding completion item: " + err;
                    }
                }

                if (completionItemResult.IsOkOrNull() is not { } completionItem)
                {
                    throw new System.NotImplementedException(
                        "Unexpected result type: " + completionItemResult.GetType());
                }

                completionItems[i] = completionItem;
            }

            return new Response.ProvideCompletionItemsResponse(completionItems);
        }

        if (responseTag.TagName is "ProvideDefinitionResponse")
        {
            if (responseTag.Arguments.Count is not 1)
            {
                return
                    "Unexpected response tag arguments count: " +
                    responseTag.Arguments.Count;
            }

            var locationsResult =
                DecodeLocationInFileList(responseTag.Arguments[0]);

            {
                if (locationsResult.IsErrOrNull() is { } err)
                {
                    return "Failed decoding locations: " + err;
                }
            }

            if (locationsResult.IsOkOrNull() is not { } locations)
            {
                throw new System.NotImplementedException("Unexpected result type: " + locationsResult.GetType());
            }

            return new Response.ProvideDefinitionResponse(locations);
        }

        if (responseTag.TagName is "TextDocumentSymbolResponse")
        {
            if (responseTag.Arguments.Count is not 1)
            {
                return
                    "Unexpected response tag arguments count: " +
                    responseTag.Arguments.Count;
            }

            if (responseTag.Arguments[0] is not ElmValue.ElmList responseList)
            {
                return
                    "Unexpected response tag argument type: " +
                    responseTag.Arguments[0].GetType();
            }

            var symbols = new DocumentSymbol[responseList.Items.Count];

            for (var i = 0; i < responseList.Items.Count; i++)
            {
                var symbolResult =
                    DocumentSymbolEncoding.Decode(responseList.Items[i]);

                {
                    if (symbolResult.IsErrOrNull() is { } err)
                    {
                        return "Failed decoding symbol at index [" + i + "]: " + err;
                    }
                }

                if (symbolResult.IsOkOrNull() is not { } symbol)
                {
                    throw new System.NotImplementedException("Unexpected result type: " + symbolResult.GetType());
                }

                symbols[i] = symbol;
            }

            return new Response.TextDocumentSymbolResponse(symbols);
        }

        if (responseTag.TagName is "TextDocumentReferencesResponse")
        {
            if (responseTag.Arguments.Count is not 1)
            {
                return
                    "Unexpected response tag arguments count: " +
                    responseTag.Arguments.Count;
            }

            var locationsResult =
                DecodeLocationInFileList(responseTag.Arguments[0]);

            {
                if (locationsResult.IsErrOrNull() is { } err)
                {
                    return "Failed decoding locations: " + err;
                }
            }

            if (locationsResult.IsOkOrNull() is not { } locations)
            {
                throw new System.NotImplementedException("Unexpected result type: " + locationsResult.GetType());
            }

            return new Response.TextDocumentReferencesResponse(locations);
        }

        if (responseTag.TagName is "TextDocumentRenameResponse")
        {
            if (responseTag.Arguments.Count is not 1)
            {
                return
                    "Unexpected response tag arguments count: " +
                    responseTag.Arguments.Count;
            }

            var workspaceEditResult =
                WorkspaceEditEncoding.Decode(responseTag.Arguments[0]);

            {
                if (workspaceEditResult.IsErrOrNull() is { } err)
                {
                    return "Failed decoding workspace edit: " + err;
                }
            }

            if (workspaceEditResult.IsOkOrNull() is not { } workspaceEdit)
            {
                throw new System.NotImplementedException("Unexpected result type: " + workspaceEditResult.GetType());
            }

            return new Response.TextDocumentRenameResponse(workspaceEdit);
        }

        return
            "Unexpected response tag: " +
            responseTag.TagName;
    }

    /// <summary>
    /// Decodes a list of file locations.
    /// </summary>
    public static Result<string, IReadOnlyList<LocationInFile>> DecodeLocationInFileList(
        ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmList list)
        {
            return "Expected Elm list, got: " + elmValue.GetType();
        }

        var locations = new LocationInFile[list.Items.Count];

        for (var i = 0; i < list.Items.Count; i++)
        {
            var locationResult =
                LocationInFileEncoding.Decode(list.Items[i]);

            {
                if (locationResult.IsErrOrNull() is { } err)
                {
                    return "Failed decoding location at index [" + i + "]: " + err;
                }
            }

            if (locationResult.IsOkOrNull() is not { } location)
            {
                throw new System.NotImplementedException("Unexpected result type: " + locationResult.GetType());
            }

            locations[i] = location;
        }

        return locations;
    }
}

/// <summary>
/// Decodes locations in files.
/// </summary>
public static class LocationInFileEncoding
{
    /// <summary>
    /// Decodes a file location from a Pine value.
    /// </summary>
    public static Result<string, LocationInFile> Decode(PineValue pineValue)
    {
        var decodeElmValueResult = ElmValueEncoding.PineValueAsElmValue(pineValue, null, null);

        {
            if (decodeElmValueResult.IsErrOrNull() is { } err)
            {
                return "Failed decoding as Elm value: " + err;
            }
        }

        if (decodeElmValueResult.IsOkOrNull() is not { } elmValue)
        {
            throw new System.NotImplementedException("Unexpected result type: " + decodeElmValueResult.GetType());
        }

        return Decode(elmValue);
    }

    /// <summary>
    /// Decodes a file location from an Elm value.
    /// </summary>
    public static Result<string, LocationInFile> Decode(ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmRecord record)
        {
            return "Expected Elm record, got: " + elmValue.GetType();
        }

        // We expect exactly 2 fields: fileLocation, range
        if (record.Fields.Count is not 2)
        {
            return "Expected 2 fields, got: " + record.Fields.Count;
        }

        if (record["fileLocation"] is not { } fileLocationValue)
        {
            return
                "Expected field 'fileLocation' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        var fileLocationDecodeResult =
            FileLocationEncoding.Decode(fileLocationValue);

        if (fileLocationDecodeResult.IsErrOrNull() is { } fileLocationDecodeErr)
        {
            return "Failed decoding file location: " + fileLocationDecodeErr;
        }

        if (fileLocationDecodeResult.IsOkOrNull() is not { } fileLocation)
        {
            throw new System.NotImplementedException("Unexpected result type: " + fileLocationDecodeResult.GetType());
        }

        if (record["range"] is not { } rangeValue)
        {
            return
                "Expected field 'range' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        var rangeDecodeResult =
            MonacoEditor.MonacoRangeEncoding.Decode(rangeValue);

        if (rangeDecodeResult.IsErrOrNull() is { } rangeDecodeErr)
        {
            return "Failed decoding range: " + rangeDecodeErr;
        }

        if (rangeDecodeResult.IsOkOrNull() is not { } range)
        {
            throw new System.NotImplementedException("Unexpected result type: " + rangeDecodeResult.GetType());
        }

        return new LocationInFile(fileLocation, range);
    }
}

/// <summary>
/// Decodes document symbols.
/// </summary>
public static class DocumentSymbolEncoding
{
    /// <summary>
    /// Decodes a document symbol from an Elm value.
    /// </summary>
    public static Result<string, DocumentSymbol> Decode(ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmTag tag)
        {
            return "Expected Elm tag, got: " + elmValue.GetType();
        }

        if (tag.TagName is "DocumentSymbol")
        {
            if (tag.Arguments.Count is not 1)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            if (tag.Arguments[0] is not ElmValue.ElmRecord record)
            {
                return
                    "Unexpected tag argument type: " +
                    tag.Arguments[0].GetType();
            }

            return DecodeDocumentSymbolStruct(record);
        }

        return "Unexpected tag name: " + tag.TagName;
    }

    /// <summary>
    /// Decodes document symbol details from an Elm value.
    /// </summary>
    public static Result<string, DocumentSymbol> DecodeDocumentSymbolStruct(ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmRecord record)
        {
            return "Expected Elm record, got: " + elmValue.GetType();
        }

        if (record.Fields.Count is not 5)
        {
            return "Expected 5 fields, got: " + record.Fields.Count;
        }

        if (record["name"] is not { } nameValue)
        {
            return
                "Expected field 'name' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        if (nameValue is not ElmValue.ElmString nameString)
        {
            return "Expected field 'name' to be a string, got: " + nameValue.GetType();
        }

        if (record["kind"] is not { } kindValue)
        {
            return
                "Expected field 'kind' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        var decodeKindResult = SymbolKindEncoding.Decode(kindValue);

        {
            if (decodeKindResult.IsErrOrNull() is { } err)
            {
                return "Failed decoding kind: " + err;
            }
        }

        if (decodeKindResult.IsOkOrNullable() is not { } kind)
        {
            throw new System.NotImplementedException("Unexpected result type: " + decodeKindResult.GetType());
        }

        if (record["range"] is not { } rangeValue)
        {
            return
                "Expected field 'range' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        var rangeDecodeResult =
            MonacoEditor.MonacoRangeEncoding.Decode(rangeValue);

        {
            if (rangeDecodeResult.IsErrOrNull() is { } rangeDecodeErr)
            {
                return "Failed decoding range: " + rangeDecodeErr;
            }
        }

        if (rangeDecodeResult.IsOkOrNull() is not { } range)
        {
            throw new System.NotImplementedException("Unexpected result type: " + rangeDecodeResult.GetType());
        }

        if (record["selectionRange"] is not { } selectionRangeValue)
        {
            return
                "Expected field 'selectionRange' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        var selectionRangeDecodeResult =
            MonacoEditor.MonacoRangeEncoding.Decode(selectionRangeValue);

        {
            if (selectionRangeDecodeResult.IsErrOrNull() is { } selectionRangeDecodeErr)
            {
                return "Failed decoding selectionRange: " + selectionRangeDecodeErr;
            }
        }

        if (selectionRangeDecodeResult.IsOkOrNull() is not { } selectionRange)
        {
            throw new System.NotImplementedException("Unexpected result type: " + selectionRangeDecodeResult.GetType());
        }

        if (record["children"] is not { } childrenValue)
        {
            return
                "Expected field 'children' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        if (childrenValue is not ElmValue.ElmList childrenList)
        {
            return "Expected field 'children' to be a list, got: " + childrenValue.GetType();
        }

        var children = new DocumentSymbol[childrenList.Items.Count];

        for (var i = 0; i < childrenList.Items.Count; i++)
        {
            var childResult = Decode(childrenList.Items[i]);

            {
                if (childResult.IsErrOrNull() is { } err)
                {
                    return "Failed decoding child at index [" + i + "]: " + err;
                }
            }

            if (childResult.IsOkOrNull() is not { } child)
            {
                throw new System.NotImplementedException("Unexpected result type: " + childResult.GetType());
            }

            children[i] = child;
        }

        return
            new DocumentSymbol(
                new DocumentSymbolStruct(
                    nameString.Value,
                    kind,
                    range,
                    selectionRange,
                    children));
    }
}

/// <summary>
/// Decodes document symbol kinds.
/// </summary>
public static class SymbolKindEncoding
{
    /// <summary>
    /// Decodes a symbol kind from an Elm value.
    /// </summary>
    public static Result<string, SymbolKind> Decode(ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmTag tag)
        {
            return "Expected Elm tag, got: " + elmValue.GetType();
        }

        if (tag.TagName is "SymbolKind_File")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.File;
        }

        if (tag.TagName is "SymbolKind_Module")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Module;
        }

        if (tag.TagName is "SymbolKind_Namespace")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Namespace;
        }

        if (tag.TagName is "SymbolKind_Package")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Package;
        }

        if (tag.TagName is "SymbolKind_Class")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Class;
        }

        if (tag.TagName is "SymbolKind_Enum")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Enum;
        }

        if (tag.TagName is "SymbolKind_Interface")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Interface;
        }

        if (tag.TagName is "SymbolKind_Function")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Function;
        }

        if (tag.TagName is "SymbolKind_Constant")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Constant;
        }

        if (tag.TagName is "SymbolKind_String")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.String;
        }

        if (tag.TagName is "SymbolKind_Number")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Number;
        }

        if (tag.TagName is "SymbolKind_Boolean")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Boolean;
        }

        if (tag.TagName is "SymbolKind_Array")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Array;
        }

        if (tag.TagName is "SymbolKind_EnumMember")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.EnumMember;
        }

        if (tag.TagName is "SymbolKind_Struct")
        {
            if (tag.Arguments.Count is not 0)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            return SymbolKind.Struct;
        }

        return "Unexpected tag name: " + tag.TagName;
    }
}

/// <summary>
/// Decodes workspace edits.
/// </summary>
public static class WorkspaceEditEncoding
{
    /// <summary>
    /// Decodes a workspace edit from an Elm value.
    /// </summary>
    public static Result<string, WorkspaceEdit> Decode(ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmList list)
        {
            return "Expected Elm list, got: " + elmValue.GetType();
        }

        var textDocumentEdits = new TextDocumentEdit[list.Items.Count];

        for (var i = 0; i < list.Items.Count; i++)
        {
            var textDocumentEditResult =
                TextDocumentEditEncoding.Decode(list.Items[i]);

            {
                if (textDocumentEditResult.IsErrOrNull() is { } err)
                {
                    return "Failed decoding text document edit at index [" + i + "]: " + err;
                }
            }

            if (textDocumentEditResult.IsOkOrNull() is not { } textDocumentEdit)
            {
                throw new System.NotImplementedException("Unexpected result type: " + textDocumentEditResult.GetType());
            }

            textDocumentEdits[i] = textDocumentEdit;
        }

        return new WorkspaceEdit(textDocumentEdits);
    }
}

/// <summary>
/// Decodes text document edits.
/// </summary>
public static class TextDocumentEditEncoding
{
    /// <summary>
    /// Decodes a text document edit from an Elm value.
    /// </summary>
    public static Result<string, TextDocumentEdit> Decode(ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmRecord record)
        {
            return "Expected Elm record, got: " + elmValue.GetType();
        }

        if (record.Fields.Count is not 2)
        {
            return "Expected 2 fields, got: " + record.Fields.Count;
        }

        if (record["filePath"] is not { } filePathValue)
        {
            return
                "Expected field 'filePath' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        if (filePathValue is not ElmValue.ElmString filePathString)
        {
            return "Expected field 'filePath' to be a string, got: " + filePathValue.GetType();
        }

        if (record["edits"] is not { } editsValue)
        {
            return
                "Expected field 'edits' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        if (editsValue is not ElmValue.ElmList editsListValue)
        {
            return "Expected field 'edits' to be a list, got: " + editsValue.GetType();
        }

        var textEdits = new TextEdit[editsListValue.Items.Count];

        for (var i = 0; i < editsListValue.Items.Count; i++)
        {
            var textEditResult = TextEditEncoding.Decode(editsListValue.Items[i]);

            {
                if (textEditResult.IsErrOrNull() is { } err)
                {
                    return "Failed decoding text edit at index [" + i + "]: " + err;
                }
            }

            if (textEditResult.IsOkOrNull() is not { } textEdit)
            {
                throw new System.NotImplementedException("Unexpected result type: " + textEditResult.GetType());
            }

            textEdits[i] = textEdit;
        }

        return new TextDocumentEdit(filePathString.Value, textEdits);
    }
}

/// <summary>
/// Decodes text edits.
/// </summary>
public static class TextEditEncoding
{
    /// <summary>
    /// Decodes a text edit from an Elm value.
    /// </summary>
    public static Result<string, TextEdit> Decode(ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmRecord record)
        {
            return "Expected Elm record, got: " + elmValue.GetType();
        }

        if (record.Fields.Count is not 2)
        {
            return "Expected 2 fields, got: " + record.Fields.Count;
        }

        if (record["range"] is not { } rangeValue)
        {
            return
                "Expected field 'range' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        var rangeDecodeResult =
            MonacoEditor.MonacoRangeEncoding.Decode(rangeValue);

        {
            if (rangeDecodeResult.IsErrOrNull() is { } rangeDecodeErr)
            {
                return "Failed decoding range: " + rangeDecodeErr;
            }
        }

        if (rangeDecodeResult.IsOkOrNull() is not { } range)
        {
            throw new System.NotImplementedException("Unexpected result type: " + rangeDecodeResult.GetType());
        }

        if (record["newText"] is not { } newTextValue)
        {
            return
                "Expected field 'newText' to be present, got: " +
                string.Join(", ", record.Fields.Select(f => f.FieldName));
        }

        if (newTextValue is not ElmValue.ElmString newTextString)
        {
            return "Expected field 'newText' to be a string, got: " + newTextValue.GetType();
        }

        return new TextEdit(range, newTextString.Value);
    }
}

/// <summary>
/// Encodes and decodes file locations.
/// </summary>
public static class FileLocationEncoding
{
    /// <summary>
    /// Encodes a file location as an Elm value.
    /// </summary>
    public static ElmValue EncodeAsElmValue(FileLocation fileLocation)
    {
        return fileLocation switch
        {
            FileLocation.WorkspaceFileLocation workspaceFileLocation =>
            ElmValue.TagInstance(
                "WorkspaceFileLocation",
                [ElmValue.StringInstance(workspaceFileLocation.FilePath)]),

            FileLocation.ElmPackageFileLocation elmPackageFileLocation =>
            ElmValue.TagInstance(
                "ElmPackageFileLocation",
                [
                ElmPackageVersionIdentiferEncoding.Encode(elmPackageFileLocation.ElmPackageVersionIdentifer),
                ElmValue.ListInstance([..elmPackageFileLocation.ModulePath.Select(ElmValue.StringInstance)])
                ]),

            _ =>
            throw new System.NotImplementedException("Unexpected file location type: " + fileLocation.GetType())
        };
    }

    /// <summary>
    /// Decodes a file location from an Elm value.
    /// </summary>
    public static Result<string, FileLocation> Decode(ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmTag tag)
        {
            return "Expected Elm tag, got: " + elmValue.GetType();
        }

        if (tag.TagName is "WorkspaceFileLocation")
        {
            if (tag.Arguments.Count is not 1)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            if (tag.Arguments[0] is not ElmValue.ElmString filePathString)
            {
                return
                    "Unexpected tag argument type: " +
                    tag.Arguments[0].GetType();
            }

            return new FileLocation.WorkspaceFileLocation(filePathString.Value);
        }

        if (tag.TagName is "ElmPackageFileLocation")
        {
            if (tag.Arguments.Count is not 2)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            var elmPackageVersionIdentiferResult =
                ElmPackageVersionIdentiferEncoding.Decode(tag.Arguments[0]);

            {
                if (elmPackageVersionIdentiferResult.IsErrOrNull() is { } err)
                {
                    return "Failed decoding Elm package version identifer: " + err;
                }
            }

            if (elmPackageVersionIdentiferResult.IsOkOrNull() is not { } elmPackageVersionIdentifer)
            {
                throw new System.NotImplementedException(
                    "Unexpected result type: " + elmPackageVersionIdentiferResult.GetType());
            }

            if (tag.Arguments[1] is not ElmValue.ElmList modulePathList)
            {
                return
                    "Unexpected tag argument type: " +
                    tag.Arguments[1].GetType();
            }

            var modulePath = new string[modulePathList.Items.Count];

            for (var i = 0; i < modulePathList.Items.Count; i++)
            {
                if (modulePathList.Items[i] is not ElmValue.ElmString modulePathString)
                {
                    return
                        "Unexpected tag argument type: " +
                        modulePathList.Items[i].GetType();
                }

                modulePath[i] = modulePathString.Value;
            }

            return new FileLocation.ElmPackageFileLocation(elmPackageVersionIdentifer, modulePath);
        }

        return "Unexpected tag name: " + tag.TagName;
    }
}

/// <summary>
/// Encodes and decodes Elm package version identifiers.
/// </summary>
public static class ElmPackageVersionIdentiferEncoding
{
    /// <summary>
    /// Encodes an Elm package version identifier.
    /// </summary>
    public static ElmValue Encode(ElmPackageVersion019Identifer elmPackageVersionIdentifer)
    {
        return
            ElmValue.TagInstance(
                "ElmPackageVersion019Identifer",
                [
                    ElmValue.StringInstance(elmPackageVersionIdentifer.PackageName),
                    ElmValue.StringInstance(elmPackageVersionIdentifer.VersionTag)
                ]);
    }

    /// <summary>
    /// Decodes an Elm package version identifier.
    /// </summary>
    public static Result<string, ElmPackageVersion019Identifer> Decode(ElmValue elmValue)
    {
        if (elmValue is not ElmValue.ElmTag tag)
        {
            return "Expected Elm tag, got: " + elmValue.GetType();
        }

        if (tag.TagName is "ElmPackageVersion019Identifer")
        {
            if (tag.Arguments.Count is not 2)
            {
                return
                    "Unexpected tag arguments count: " +
                    tag.Arguments.Count;
            }

            if (tag.Arguments[0] is not ElmValue.ElmString packageNameString)
            {
                return
                    "Unexpected tag argument type: " +
                    tag.Arguments[0].GetType();
            }

            if (tag.Arguments[1] is not ElmValue.ElmString versionTagString)
            {
                return
                    "Unexpected tag argument type: " +
                    tag.Arguments[1].GetType();
            }

            return
                new ElmPackageVersion019Identifer(
                    PackageName: packageNameString.Value,
                    VersionTag: versionTagString.Value);
        }

        return "Unexpected tag name: " + tag.TagName;
    }
}
