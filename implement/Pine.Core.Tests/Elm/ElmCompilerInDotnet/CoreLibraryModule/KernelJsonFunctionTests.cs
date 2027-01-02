using AwesomeAssertions;
using Pine.Core.CodeAnalysis;
using Pine.Core.Elm;
using Pine.Core.Elm.ElmCompilerInDotnet;
using Pine.Core.Elm.ElmInElm;
using Pine.Core.Encodings;
using Pine.Core.Files;
using Pine.Core.PineLanguage;
using Pine.Core.Runtime.IntermediateVM;
using Pine.Core.Tests.Testing;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using Xunit;

using Retained = Pine.Core.Runtime.InternalExpression;

namespace Pine.Core.Tests.Elm.ElmCompilerInDotnet.CoreLibraryModule;

public partial class KernelJsonFunctionTests
{
    /// <summary>
    /// Elm test module that imports Json.Encode and Json.Decode and provides
    /// test functions. Decoders stay inside Elm source so we never have to
    /// pass closures through C#.
    /// </summary>
    private const string TestModuleSource =
        """"
        module JsonTest exposing (..)

        import Dict
        import Array
        import Json.Decode
        import Json.Encode
        import Set


        -- ====== parseJsonStringToValue wrapper ======

        parseJsonToValue : String -> Result String Json.Encode.Value
        parseJsonToValue s =
            Json.Decode.parseJsonStringToValue s


        -- ====== Generic encode wrapper ======

        encodeValue : Json.Encode.Value -> String
        encodeValue val =
            Json.Encode.encode 0 val


        -- ====== Encode-decode roundtrip ======

        encodeDecodeRoundtrip : Json.Encode.Value -> Result String Json.Encode.Value
        encodeDecodeRoundtrip val =
            Json.Decode.parseJsonStringToValue (Json.Encode.encode 0 val)


        -- ====== Diagnostic: nested constructor pattern tests ======

        type Wrapper
            = WrapBool Bool
            | WrapInt Int

        testNestedPatternTrue : Int -> String
        testNestedPatternTrue _ =
            case WrapBool True of
                WrapBool True ->
                    "matched-true"

                WrapBool False ->
                    "matched-false"

                _ ->
                    "no-match"

        testNestedPatternFalse : Int -> String
        testNestedPatternFalse _ =
            case WrapBool False of
                WrapBool True ->
                    "matched-true"

                WrapBool False ->
                    "matched-false"

                _ ->
                    "no-match"

        testBoolPatternDirect : Bool -> String
        testBoolPatternDirect b =
            case b of
                True ->
                    "is-true"

                False ->
                    "is-false"

        testBoolValueEncode : Bool -> String
        testBoolValueEncode b =
            let
                value = Json.Encode.bool b
            in
            Json.Encode.encode 0 value

        testBoolDirectEncode : Int -> String
        testBoolDirectEncode _ =
            let
                value = Json.Encode.BoolValue True
            in
            case value of
                Json.Encode.BoolValue True ->
                    "got-true"

                Json.Encode.BoolValue False ->
                    "got-false"

                _ ->
                    "other"


        -- ====== Diagnostic helpers for control-character escape regression ======

        diagCharCode : Char -> Int
        diagCharCode c =
            Char.toCode c

        diagCharCodeOf001F : Int -> Int
        diagCharCodeOf001F _ =
            Char.toCode '\u{001F}'

        diagBitAnd0F : Int -> Int
        diagBitAnd0F n =
            Pine_kernel.bit_and
                [ Pine_kernel.skip [ 1, 15 ]
                , Pine_kernel.skip [ 1, n ]
                ]

        diagEncodeOneChar : Char -> String
        diagEncodeOneChar c =
            Json.Encode.encode 0 (Json.Encode.string (String.fromChar c))

        diagHexNibbleZero : Int -> Char
        diagHexNibbleZero _ =
            myHexDigitCharFromNibble (Pine_kernel.skip [ 1, 0 ])

        diagHexNibbleFifteen : Int -> Char
        diagHexNibbleFifteen _ =
            myHexDigitCharFromNibble (Pine_kernel.skip [ 1, 15 ])

        diagHexNibble : Int -> Char
        diagHexNibble n =
            myHexDigitCharFromNibble (Pine_kernel.skip [ 1, n ])

        diagShortChain : Int -> Char
        diagShortChain n =
            let
                nibble =
                    Pine_kernel.skip [ 1, n ]
            in
            if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 0 ] ] then
                'a'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 1 ] ] then
                'b'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 2 ] ] then
                'c'
            else
                'z'

        diagFiveChain : Int -> Char
        diagFiveChain n =
            let
                nibble =
                    Pine_kernel.skip [ 1, n ]
            in
            if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 0 ] ] then
                'a'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 1 ] ] then
                'b'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 2 ] ] then
                'c'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 3 ] ] then
                'd'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 4 ] ] then
                'e'
            else
                'z'

        diagTwoChain : Int -> Char
        diagTwoChain n =
            let
                nibble =
                    Pine_kernel.skip [ 1, n ]
            in
            if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 0 ] ] then
                'a'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 1 ] ] then
                'b'
            else
                'z'

        diagFourChain : Int -> Char
        diagFourChain n =
            let
                nibble =
                    Pine_kernel.skip [ 1, n ]
            in
            if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 0 ] ] then
                'a'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 1 ] ] then
                'b'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 2 ] ] then
                'c'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 3 ] ] then
                'd'
            else
                'z'

        myHexDigitCharFromNibble : Int -> Char
        myHexDigitCharFromNibble nibble =
            if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 0 ] ] then
                '0'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 1 ] ] then
                '1'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 2 ] ] then
                '2'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 3 ] ] then
                '3'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 4 ] ] then
                '4'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 5 ] ] then
                '5'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 6 ] ] then
                '6'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 7 ] ] then
                '7'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 8 ] ] then
                '8'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 9 ] ] then
                '9'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 10 ] ] then
                'A'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 11 ] ] then
                'B'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 12 ] ] then
                'C'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 13 ] ] then
                'D'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 14 ] ] then
                'E'
            else if Pine_kernel.equal [ nibble, Pine_kernel.skip [ 1, 15 ] ] then
                'F'
            else
                '?'


        -- ====== Generic decoder wrappers ======

        decodeStringInt : String -> Result Json.Decode.Error Int
        decodeStringInt json =
            Json.Decode.decodeString Json.Decode.int json

        decodeStringString : String -> Result Json.Decode.Error String
        decodeStringString json =
            Json.Decode.decodeString Json.Decode.string json

        decodeStringBool : String -> Result Json.Decode.Error Bool
        decodeStringBool json =
            Json.Decode.decodeString Json.Decode.bool json

        decodeStringFloat : String -> Result Json.Decode.Error Float
        decodeStringFloat json =
            Json.Decode.decodeString Json.Decode.float json

        decodeNullBool : String -> Result Json.Decode.Error Bool
        decodeNullBool json =
            Json.Decode.decodeString (Json.Decode.null False) json

        decodeNullInt : String -> Result Json.Decode.Error Int
        decodeNullInt json =
            Json.Decode.decodeString (Json.Decode.null 42) json

        decodeSucceed42 : String -> Result Json.Decode.Error Int
        decodeSucceed42 json =
            Json.Decode.decodeString (Json.Decode.succeed 42) json

        decodeFail : String -> Result Json.Decode.Error Int
        decodeFail json =
            Json.Decode.decodeString (Json.Decode.fail "my error") json

        decodeNullableInt : String -> Result Json.Decode.Error (Maybe Int)
        decodeNullableInt json =
            Json.Decode.decodeString (Json.Decode.nullable Json.Decode.int) json

        decodeListInt : String -> Result Json.Decode.Error (List Int)
        decodeListInt json =
            Json.Decode.decodeString (Json.Decode.list Json.Decode.int) json

        decodeListBool : String -> Result Json.Decode.Error (List Bool)
        decodeListBool json =
            Json.Decode.decodeString (Json.Decode.list Json.Decode.bool) json

        decodeFieldInt : String -> String -> Result Json.Decode.Error Int
        decodeFieldInt fieldName json =
            Json.Decode.decodeString (Json.Decode.field fieldName Json.Decode.int) json

        decodeFieldString : String -> String -> Result Json.Decode.Error String
        decodeFieldString fieldName json =
            Json.Decode.decodeString (Json.Decode.field fieldName Json.Decode.string) json

        decodeIndexString : Int -> String -> Result Json.Decode.Error String
        decodeIndexString idx json =
            Json.Decode.decodeString (Json.Decode.index idx Json.Decode.string) json

        decodeMapStringLength : String -> Result Json.Decode.Error Int
        decodeMapStringLength json =
            Json.Decode.decodeString (Json.Decode.map String.length Json.Decode.string) json

        decodeMap2Point : String -> Result Json.Decode.Error { x : Int, y : Int }
        decodeMap2Point json =
            let
                decoder =
                    Json.Decode.map2 (\x y -> { x = x, y = y })
                        (Json.Decode.field "x" Json.Decode.int)
                        (Json.Decode.field "y" Json.Decode.int)
            in
            Json.Decode.decodeString decoder json

        decodeMap3Person : String -> Result Json.Decode.Error { name : String, age : Int, height : Int }
        decodeMap3Person json =
            let
                decoder =
                    Json.Decode.map3 (\n a h -> { name = n, age = a, height = h })
                        (Json.Decode.field "name" Json.Decode.string)
                        (Json.Decode.field "age" Json.Decode.int)
                        (Json.Decode.field "height" Json.Decode.int)
            in
            Json.Decode.decodeString decoder json

        versionHelp : Int -> Json.Decode.Decoder String
        versionHelp version =
            case version of
                3 ->
                    Json.Decode.field "data" Json.Decode.string

                _ ->
                    Json.Decode.fail "unsupported version"

        decodeAndThenVersion : String -> Result Json.Decode.Error String
        decodeAndThenVersion json =
            let
                decoder =
                    Json.Decode.field "version" Json.Decode.int
                        |> Json.Decode.andThen versionHelp
            in
            Json.Decode.decodeString decoder json

        decodeBadIntList : String -> Result Json.Decode.Error (List Int)
        decodeBadIntList json =
            let
                badInt =
                    Json.Decode.oneOf [ Json.Decode.int, Json.Decode.null 0 ]
            in
            Json.Decode.decodeString (Json.Decode.list badInt) json

        decodeOneOfEmpty : String -> Result Json.Decode.Error Int
        decodeOneOfEmpty json =
            Json.Decode.decodeString (Json.Decode.oneOf []) json

        decodeOneOfIntNull : String -> Result Json.Decode.Error Int
        decodeOneOfIntNull json =
            Json.Decode.decodeString (Json.Decode.oneOf [ Json.Decode.int, Json.Decode.null 0 ]) json

        -- lazy: for recursive structures
        type alias Comment =
            { message : String
            , responses : List Comment
            }

        commentDecoder : Json.Decode.Decoder Comment
        commentDecoder =
            Json.Decode.map2 (\m r -> { message = m, responses = r })
                (Json.Decode.field "message" Json.Decode.string)
                (Json.Decode.field "responses" (Json.Decode.list (Json.Decode.lazy (\_ -> commentDecoder))))

        decodeLazyCommentMessage : String -> Result Json.Decode.Error String
        decodeLazyCommentMessage json =
            case Json.Decode.decodeString commentDecoder json of
                Ok comment ->
                    Ok comment.message

                Err err ->
                    Err err

        decodeLazyCommentResponseCount : String -> Result Json.Decode.Error Int
        decodeLazyCommentResponseCount json =
            case Json.Decode.decodeString commentDecoder json of
                Ok comment ->
                    Ok (List.length comment.responses)

                Err err ->
                    Err err

        decodeAtString : List String -> String -> Result Json.Decode.Error String
        decodeAtString path json =
            Json.Decode.decodeString (Json.Decode.at path Json.Decode.string) json

        decodeAtInt : List String -> String -> Result Json.Decode.Error Int
        decodeAtInt path json =
            Json.Decode.decodeString (Json.Decode.at path Json.Decode.int) json

        decodeMaybeFieldInt : String -> String -> Result Json.Decode.Error (Maybe Int)
        decodeMaybeFieldInt fieldName json =
            Json.Decode.decodeString (Json.Decode.maybe (Json.Decode.field fieldName Json.Decode.int)) json

        decodeKeyValuePairsInt : String -> Result Json.Decode.Error (List ( String, Int ))
        decodeKeyValuePairsInt json =
            Json.Decode.decodeString (Json.Decode.keyValuePairs Json.Decode.int) json

        decodeDictGetInt : String -> String -> Maybe Int
        decodeDictGetInt key json =
            case Json.Decode.decodeString (Json.Decode.dict Json.Decode.int) json of
                Ok d ->
                    Dict.get key d

                Err _ ->
                    Nothing

        decodeDictSizeInt : String -> Int
        decodeDictSizeInt json =
            case Json.Decode.decodeString (Json.Decode.dict Json.Decode.int) json of
                Ok d ->
                    Dict.size d

                Err _ ->
                    -1

        decodeOneOrMoreListInt : String -> Result Json.Decode.Error (List Int)
        decodeOneOrMoreListInt json =
            let
                decoder =
                    Json.Decode.oneOrMore (\first rest -> first :: rest) Json.Decode.int
            in
            Json.Decode.decodeString decoder json

        decodeNestedListInt : String -> Result Json.Decode.Error (List (List Int))
        decodeNestedListInt json =
            Json.Decode.decodeString (Json.Decode.list (Json.Decode.list Json.Decode.int)) json

        decodeMap2Sum : String -> Result Json.Decode.Error Int
        decodeMap2Sum json =
            let
                decoder =
                    Json.Decode.map2 (\a b -> a + b)
                        (Json.Decode.field "x" Json.Decode.int)
                        (Json.Decode.field "y" Json.Decode.int)
            in
            Json.Decode.decodeString decoder json

        decodeValueInt : Json.Encode.Value -> Result Json.Decode.Error Int
        decodeValueInt val =
            Json.Decode.decodeValue Json.Decode.int val

        decodeValueString : Json.Encode.Value -> Result Json.Decode.Error String
        decodeValueString val =
            Json.Decode.decodeValue Json.Decode.string val
        """" + JsonApiRegressionDeclarations;

    private static readonly Lazy<ElmInteractiveEnvironment.ParsedInteractiveEnvironment> s_env =
        new(
            () =>
            {
                var kernelModulesTree =
                    BundledFiles.ElmKernelModulesDefault.Value;

                // Add our test module to the kernel modules tree
                var treeWithTest =
                    kernelModulesTree.SetNodeAtPathSorted(
                        ["JsonTest.elm"],
                        FileTree.File(Encoding.UTF8.GetBytes(TestModuleSource)));

                var rootFilePaths =
                    treeWithTest.EnumerateFilesTransitive()
                    .Where(
                        b =>
                        b.path[^1].Equals("JsonTest.elm", StringComparison.OrdinalIgnoreCase))
                    .Select(b => (IReadOnlyList<string>)b.path)
                    .ToList();

                var compiledEnv =
                    ElmCompilerTestHelper.CompileInteractiveEnvironmentFromFiles(
                        treeWithTest,
                        rootFilePaths: rootFilePaths)
                    .Map(r => r.compiledEnvValue)
                    .Extract(err => throw new Exception("Failed compiling: " + err));

                return
                    ElmInteractiveEnvironment.ParseInteractiveEnvironment(compiledEnv)
                    .Extract(err => throw new Exception("Failed parsing: " + err));
            });

    private static PineValue GetTestFunction(string name) =>
        s_env.Value.Modules
        .First(m => m.moduleName is "JsonTest")
        .moduleContent.FunctionDeclarations[name];

    private static readonly Lazy<ElmInteractiveEnvironment.ParsedInteractiveEnvironment> s_encodeOptimizationEnv =
        new(
            () =>
            {
                var compiled =
                    ElmCompiler.CompileInteractiveEnvironment(
                        BundledFiles.ElmKernelModulesDefault.Value,
                        [
                        DeclQualifiedName.Create(["Json", "Encode"], "objectKeyIndex"),
                        DeclQualifiedName.Create(["Json", "Encode"], "encodeIndentedItems")
                        ])
                    .Extract(error => throw new InvalidOperationException(error));

                return
                    ElmInteractiveEnvironment.ParseInteractiveEnvironment(compiled.compiledEnvValue)
                    .Extract(error => throw new InvalidOperationException(error));
            });

    private static PineValue GetEncodeFunction(string name) =>
        s_encodeOptimizationEnv.Value.Modules.Single(module => module.moduleName is "Json.Encode")
        .moduleContent.FunctionDeclarations[name];

    [Fact]
    public void Json_Encode_object_key_bounds_use_one_VM_instruction()
    {
        var function = GetEncodeFunction("objectKeyIndex");

        var body =
            FunctionRecord.ParseFunctionRecordTagged(function, new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error)).InnerFunction;

        var comparisons =
            Retained.Expression.EnumerateSelfAndDescendants(Retained.ExpressionConversion.FromCanonical(body))
            .OfType<Retained.Expression.IntegerComparison>().ToList();

        comparisons.Should().Contain(
            lower =>
            !lower.Strict && lower.Right == new Retained.Expression.Literal(IntegerEncoding.EncodeSignedInteger(0)) &&
            comparisons.Any(
                upper => upper.Strict && upper.Right == lower.Left &&
                    upper.Left == new Retained.Expression.Literal(IntegerEncoding.EncodeSignedInteger(4294967295))));

        var frames = new List<StackFrameInstructions>();

        var (value, _) =
            CoreLibraryTestHelper.ApplyGenericWithProfiling(
                function,
                [String("4294967294")],
                _profilingVm,
                (in frame) => frames.Add(frame.Instructions));

        value.Should().Be(JustOf(Integer(4294967294)));

        frames.SelectMany(frame => frame.Instructions)
            .Where(instruction => instruction.Kind == StackInstructionKind.Int_In_Range_Const)
            .Should().ContainSingle().Which.IntegerRange.Should().Be(
            new StackInstruction.InclusiveIntegerBounds(0, 4294967294));

        ApplyUnary(function, String("0")).Should().Be(JustOf(Integer(0)));
        ApplyUnary(function, String("-1")).Should().Be(s_nothing);
        ApplyUnary(function, String("4294967295")).Should().Be(s_nothing);
        ApplyUnary(function, String("01")).Should().Be(s_nothing);
    }

    [Fact]
    public void Json_Encode_indented_items_wrap_one_seven_operand_concat()
    {
        var function = GetEncodeFunction("encodeIndentedItems");

        var body =
            FunctionRecord.ParseFunctionRecordTagged(function, new PineVMParseCache())
            .Extract(error => throw new InvalidOperationException(error)).InnerFunction;

        var taggedString =
            Expression.EnumerateSelfAndDescendants(body).OfType<Expression.List>()
            .Where(
                list => list.Items is
                [_, Expression.Litral tag, Expression.Builtin { Function: "concat", Input: Expression.List { Items.Count: 7 } }] &&
                    tag.Value == ElmValue.ElmStringTypeTagNameAsValue)
            .Should().ContainSingle().Which;

        var operands = (Expression.List)((Expression.Builtin)taggedString.Items[2]).Input;

        foreach (var index in new[] { 0, 2, 3, 5, 6 })
        {
            var head = operands.Items[index].Should().BeOfType<Expression.Builtin>().Which;
            head.Function.Should().Be("head");

            var skip = head.Input.Should().BeOfType<Expression.Builtin>().Which;
            skip.Function.Should().Be("skip");

            ((Expression.List)skip.Input).Items[0].Should().Be(
                Expression.LitralInst(IntegerEncoding.EncodeSignedInteger(2)));
        }

        CoreLibraryTestHelper.ApplyGeneric(
            function,
            [Integer(2), Integer(1), String("["), String("]"), ElmList(String("1"), String("2"))],
            s_vm)
            .Should().Be(String("[\n   1,\n   2\n ]"));
    }

    private readonly Core.Runtime.IntermediateVM.PineVM _profilingVm =
        ElmCompilerTestHelper.PineVMForProfiling(_ => { });

    private static readonly Core.Runtime.IntermediateVM.PineVM s_vm =
        ElmCompilerTestHelper.PineVMForProfiling(_ => { });

    private static ElmValue ApplyUnary(PineValue functionValue, ElmValue argument) =>
        CoreLibraryTestHelper.ApplyUnary(functionValue, argument, s_vm);

    private static ElmValue ApplyBinary(PineValue functionValue, ElmValue arg1, ElmValue arg2) =>
        CoreLibraryTestHelper.ApplyBinary(functionValue, arg1, arg2, s_vm);

    private static ElmValue Integer(long i) =>
        ElmValue.Integer(i);

    private static ElmValue String(string s) =>
        ElmValue.StringInstance(s);

    private static ElmValue ElmList(params ElmValue[] items) =>
        ElmValue.ListInstance([.. items]);

    private static ElmValue OkOf(ElmValue inner) =>
        ElmValue.TagInstance("Ok", [inner]);

    private static readonly ElmValue s_true = ElmValue.TagInstance("True", []);

    private static readonly ElmValue s_false = ElmValue.TagInstance("False", []);

    private static readonly ElmValue s_nothing = ElmValue.TagInstance("Nothing", []);

    private static ElmValue JustOf(ElmValue inner) =>
        ElmValue.TagInstance("Just", [inner]);

    private static ElmValue CallThunk(string name) =>
        ApplyUnary(GetTestFunction(name), Integer(0));

    // ===== Json.Encode.Value construction helpers =====

    private static readonly ElmValue s_jsonNull = ElmValue.TagInstance("NullValue", []);

    private static ElmValue JsonInt(long n) =>
        ElmValue.TagInstance("IntValue", [Integer(n)]);

    private static ElmValue JsonBool(ElmValue b) =>
        ElmValue.TagInstance("BoolValue", [b]);

    private static ElmValue JsonString(string s) =>
        ElmValue.TagInstance("StringValue", [String(s)]);

    private static ElmValue JsonFloat(string s) =>
        ElmValue.TagInstance("FloatValue", [String(s)]);

    private static ElmValue JsonArray(params ElmValue[] items) =>
        ElmValue.TagInstance("ArrayValue", [ElmList(items)]);

    private static ElmValue JsonObject(params ElmValue[] entries) =>
        ElmValue.TagInstance("ObjectValue", [ElmList(entries)]);

    private static ElmValue JsonEntry(string key, ElmValue value) =>
        ElmValue.ListInstance([String(key), value]);

    private static ElmValue ParseJson(string json) =>
        ApplyUnary(GetTestFunction("parseJsonToValue"), String(json));

    private static ElmValue EncodeValue(ElmValue jsonValue) =>
        ApplyUnary(GetTestFunction("encodeValue"), jsonValue);

    private static ElmValue EncodeDecodeRoundtrip(ElmValue jsonValue) =>
        ApplyUnary(GetTestFunction("encodeDecodeRoundtrip"), jsonValue);

    private static void AssertIsErr(ElmValue result)
    {
        result.Should().BeOfType<ElmValue.ElmTag>();
        ((ElmValue.ElmTag)result).TagName.Should().Be("Err");
    }

    // ===== Generic decoder call helpers =====

    private static ElmValue DecodeStringInt(string json) =>
        ApplyUnary(GetTestFunction("decodeStringInt"), String(json));

    private static ElmValue DecodeStringString(string json) =>
        ApplyUnary(GetTestFunction("decodeStringString"), String(json));

    private static ElmValue DecodeStringBool(string json) =>
        ApplyUnary(GetTestFunction("decodeStringBool"), String(json));

    private static ElmValue DecodeStringFloat(string json) =>
        ApplyUnary(GetTestFunction("decodeStringFloat"), String(json));

    private static ElmValue DecodeNullBool(string json) =>
        ApplyUnary(GetTestFunction("decodeNullBool"), String(json));

    private static ElmValue DecodeNullInt(string json) =>
        ApplyUnary(GetTestFunction("decodeNullInt"), String(json));

    private static ElmValue DecodeSucceed42(string json) =>
        ApplyUnary(GetTestFunction("decodeSucceed42"), String(json));

    private static ElmValue DecodeFail(string json) =>
        ApplyUnary(GetTestFunction("decodeFail"), String(json));

    private static ElmValue DecodeNullableInt(string json) =>
        ApplyUnary(GetTestFunction("decodeNullableInt"), String(json));

    private static ElmValue DecodeListInt(string json) =>
        ApplyUnary(GetTestFunction("decodeListInt"), String(json));

    private static ElmValue DecodeListBool(string json) =>
        ApplyUnary(GetTestFunction("decodeListBool"), String(json));

    private static ElmValue DecodeFieldInt(string fieldName, string json) =>
        ApplyBinary(GetTestFunction("decodeFieldInt"), String(fieldName), String(json));

    private static ElmValue DecodeFieldString(string fieldName, string json) =>
        ApplyBinary(GetTestFunction("decodeFieldString"), String(fieldName), String(json));

    private static ElmValue DecodeIndexString(long index, string json) =>
        ApplyBinary(GetTestFunction("decodeIndexString"), Integer(index), String(json));

    private static ElmValue DecodeMapStringLength(string json) =>
        ApplyUnary(GetTestFunction("decodeMapStringLength"), String(json));

    private static ElmValue DecodeMap2Point(string json) =>
        ApplyUnary(GetTestFunction("decodeMap2Point"), String(json));

    private static ElmValue DecodeMap3Person(string json) =>
        ApplyUnary(GetTestFunction("decodeMap3Person"), String(json));

    private static ElmValue DecodeAndThenVersion(string json) =>
        ApplyUnary(GetTestFunction("decodeAndThenVersion"), String(json));

    private static ElmValue DecodeBadIntList(string json) =>
        ApplyUnary(GetTestFunction("decodeBadIntList"), String(json));

    private static ElmValue DecodeOneOfEmpty(string json) =>
        ApplyUnary(GetTestFunction("decodeOneOfEmpty"), String(json));

    private static ElmValue DecodeOneOfIntNull(string json) =>
        ApplyUnary(GetTestFunction("decodeOneOfIntNull"), String(json));

    private static ElmValue DecodeLazyCommentMessage(string json) =>
        ApplyUnary(GetTestFunction("decodeLazyCommentMessage"), String(json));

    private static ElmValue DecodeLazyCommentResponseCount(string json) =>
        ApplyUnary(GetTestFunction("decodeLazyCommentResponseCount"), String(json));

    private static ElmValue DecodeAtString(ElmValue path, string json) =>
        ApplyBinary(GetTestFunction("decodeAtString"), path, String(json));

    private static ElmValue DecodeAtInt(ElmValue path, string json) =>
        ApplyBinary(GetTestFunction("decodeAtInt"), path, String(json));

    private static ElmValue DecodeMaybeFieldInt(string fieldName, string json) =>
        ApplyBinary(GetTestFunction("decodeMaybeFieldInt"), String(fieldName), String(json));

    private static ElmValue DecodeKeyValuePairsInt(string json) =>
        ApplyUnary(GetTestFunction("decodeKeyValuePairsInt"), String(json));

    private static ElmValue DecodeDictGetInt(string key, string json) =>
        ApplyBinary(GetTestFunction("decodeDictGetInt"), String(key), String(json));

    private static ElmValue DecodeDictSizeInt(string json) =>
        ApplyUnary(GetTestFunction("decodeDictSizeInt"), String(json));

    private static ElmValue DecodeOneOrMoreListInt(string json) =>
        ApplyUnary(GetTestFunction("decodeOneOrMoreListInt"), String(json));

    private static ElmValue DecodeNestedListInt(string json) =>
        ApplyUnary(GetTestFunction("decodeNestedListInt"), String(json));

    private static ElmValue DecodeMap2Sum(string json) =>
        ApplyUnary(GetTestFunction("decodeMap2Sum"), String(json));

    private static ElmValue DecodeValueInt(ElmValue value) =>
        ApplyUnary(GetTestFunction("decodeValueInt"), value);

    private static ElmValue DecodeValueString(ElmValue value) =>
        ApplyUnary(GetTestFunction("decodeValueString"), value);

    // ===== Diagnostic: nested constructor pattern tests =====

    [Fact]
    public void Diagnostic_nested_pattern_true()
    {
        CallThunk("testNestedPatternTrue").Should().Be(String("matched-true"));
    }

    [Fact]
    public void Diagnostic_nested_pattern_false()
    {
        CallThunk("testNestedPatternFalse").Should().Be(String("matched-false"));
    }

    [Fact]
    public void Diagnostic_bool_pattern_direct_true()
    {
        ApplyUnary(GetTestFunction("testBoolPatternDirect"), s_true).Should().Be(String("is-true"));
    }

    [Fact]
    public void Diagnostic_bool_pattern_direct_false()
    {
        ApplyUnary(GetTestFunction("testBoolPatternDirect"), s_false).Should().Be(String("is-false"));
    }

    [Fact]
    public void Diagnostic_bool_value_encode_true()
    {
        ApplyUnary(GetTestFunction("testBoolValueEncode"), s_true).Should().Be(String("true"));
    }

    [Fact]
    public void Diagnostic_bool_value_encode_false()
    {
        ApplyUnary(GetTestFunction("testBoolValueEncode"), s_false).Should().Be(String("false"));
    }

    [Fact]
    public void Diagnostic_bool_direct_encode()
    {
        CallThunk("testBoolDirectEncode").Should().Be(String("got-true"));
    }

    // ===== parseJsonStringToValue: error cases =====

    [Fact]
    public void ParseJson_empty_string()
    {
        AssertIsErr(ParseJson(""));
    }

    [Fact]
    public void ParseJson_invalid_text()
    {
        AssertIsErr(ParseJson("invalid"));
    }

    [Fact]
    public void ParseJson_trailing_text()
    {
        AssertIsErr(ParseJson("42 extra"));
    }

    [Fact]
    public void ParseJson_just_whitespace()
    {
        AssertIsErr(ParseJson("   "));
    }

    [Fact]
    public void ParseJson_unclosed_string()
    {
        AssertIsErr(ParseJson("\"hello"));
    }

    [Fact]
    public void ParseJson_unclosed_array()
    {
        AssertIsErr(ParseJson("[1, 2"));
    }

    [Fact]
    public void ParseJson_unclosed_object()
    {
        AssertIsErr(ParseJson("{\"x\": 1"));
    }

    // ===== parseJsonStringToValue: success cases =====

    [Fact]
    public void ParseJson_null()
    {
        ParseJson("null").Should().Be(OkOf(s_jsonNull));
    }

    [Fact]
    public void ParseJson_true()
    {
        ParseJson("true").Should().Be(OkOf(JsonBool(s_true)));
    }

    [Fact]
    public void ParseJson_false()
    {
        ParseJson("false").Should().Be(OkOf(JsonBool(s_false)));
    }

    [Fact]
    public void ParseJson_int_zero()
    {
        ParseJson("0").Should().Be(OkOf(JsonInt(0)));
    }

    [Fact]
    public void ParseJson_int_positive()
    {
        ParseJson("123").Should().Be(OkOf(JsonInt(123)));
    }

    [Fact]
    public void ParseJson_int_negative()
    {
        ParseJson("-7").Should().Be(OkOf(JsonInt(-7)));
    }

    [Fact]
    public void ParseJson_int_large()
    {
        ParseJson("1000000").Should().Be(OkOf(JsonInt(1000000)));
    }

    [Fact]
    public void ParseJson_float()
    {
        ParseJson("3.14").Should().Be(OkOf(JsonFloat("3.14")));
    }

    [Fact]
    public void ParseJson_string_empty()
    {
        ParseJson("\"\"").Should().Be(OkOf(JsonString("")));
    }

    [Fact]
    public void ParseJson_string_hello()
    {
        ParseJson("\"hello\"").Should().Be(OkOf(JsonString("hello")));
    }

    [Fact]
    public void ParseJson_string_with_escape()
    {
        ParseJson("\"hello\\nworld\"").Should().Be(OkOf(JsonString("hello\nworld")));
    }

    [Fact]
    public void ParseJson_array_empty()
    {
        ParseJson("[]").Should().Be(OkOf(JsonArray()));
    }

    [Fact]
    public void ParseJson_array_ints()
    {
        ParseJson("[1,2,3]").Should().Be(OkOf(JsonArray(JsonInt(1), JsonInt(2), JsonInt(3))));
    }

    [Fact]
    public void ParseJson_array_mixed()
    {
        ParseJson("[true,null,42]").Should().Be(
            OkOf(JsonArray(JsonBool(s_true), s_jsonNull, JsonInt(42))));
    }

    [Fact]
    public void ParseJson_array_nested()
    {
        ParseJson("[[1,2],[3]]").Should().Be(
            OkOf(
                JsonArray(
                    JsonArray(JsonInt(1), JsonInt(2)),
                    JsonArray(JsonInt(3)))));
    }

    [Fact]
    public void ParseJson_object_empty()
    {
        ParseJson("{}").Should().Be(OkOf(JsonObject()));
    }

    [Fact]
    public void ParseJson_object_single()
    {
        ParseJson("{\"x\":1}").Should().Be(
            OkOf(JsonObject(JsonEntry("x", JsonInt(1)))));
    }

    [Fact]
    public void ParseJson_object_multiple()
    {
        ParseJson("{\"name\":\"Tom\",\"age\":42}").Should().Be(
            OkOf(
                JsonObject(
                    JsonEntry("name", JsonString("Tom")),
                    JsonEntry("age", JsonInt(42)))));
    }

    [Fact]
    public void ParseJson_object_nested()
    {
        ParseJson("{\"a\":{\"b\":2}}").Should().Be(
            OkOf(
                JsonObject(
                    JsonEntry("a", JsonObject(JsonEntry("b", JsonInt(2)))))));
    }

    [Fact]
    public void ParseJson_with_whitespace()
    {
        ParseJson("  42  ").Should().Be(OkOf(JsonInt(42)));
    }

    // ===== Json.Encode via encodeValue =====

    [Fact]
    public void Encode_string_empty()
    {
        EncodeValue(JsonString("")).Should().Be(String("\"\""));
    }

    [Fact]
    public void Encode_string_abc()
    {
        EncodeValue(JsonString("abc")).Should().Be(String("\"abc\""));
    }

    [Fact]
    public void Encode_string_hello()
    {
        EncodeValue(JsonString("hello")).Should().Be(String("\"hello\""));
    }

    [Fact]
    public void Encode_int_42()
    {
        EncodeValue(JsonInt(42)).Should().Be(String("42"));
    }

    [Fact]
    public void Encode_int_neg7()
    {
        EncodeValue(JsonInt(-7)).Should().Be(String("-7"));
    }

    [Fact]
    public void Encode_int_0()
    {
        EncodeValue(JsonInt(0)).Should().Be(String("0"));
    }

    [Fact]
    public void Encode_bool_true()
    {
        EncodeValue(JsonBool(s_true)).Should().Be(String("true"));
    }

    [Fact]
    public void Encode_bool_false()
    {
        EncodeValue(JsonBool(s_false)).Should().Be(String("false"));
    }

    [Fact]
    public void Encode_null()
    {
        EncodeValue(s_jsonNull).Should().Be(String("null"));
    }

    [Fact]
    public void Encode_list_int()
    {
        EncodeValue(JsonArray(JsonInt(1), JsonInt(3), JsonInt(4))).Should().Be(String("[1,3,4]"));
    }

    [Fact]
    public void Encode_list_bool()
    {
        EncodeValue(JsonArray(JsonBool(s_true), JsonBool(s_false))).Should().Be(String("[true,false]"));
    }

    [Fact]
    public void Encode_list_string()
    {
        EncodeValue(JsonArray(JsonString("a"), JsonString("b"))).Should().Be(String("[\"a\",\"b\"]"));
    }

    [Fact]
    public void Encode_list_empty()
    {
        EncodeValue(JsonArray()).Should().Be(String("[]"));
    }

    [Fact]
    public void Encode_object()
    {
        EncodeValue(
            JsonObject(
                JsonEntry("name", JsonString("Tom")),
                JsonEntry("age", JsonInt(42))))
            .Should().Be(String("{\"name\":\"Tom\",\"age\":42}"));
    }

    [Fact]
    public void Encode_object_empty()
    {
        EncodeValue(JsonObject()).Should().Be(String("{}"));
    }

    [Fact]
    public void Encode_nested_object()
    {
        EncodeValue(
            JsonObject(
                JsonEntry(
                    "x",
                    JsonObject(
                        JsonEntry("y", JsonInt(1))))))
            .Should().Be(String("{\"x\":{\"y\":1}}"));
    }

    [Fact]
    public void Encode_string_with_quote()
    {
        EncodeValue(JsonString("say \"hi\"")).Should().Be(String("\"say \\\"hi\\\"\""));
    }

    [Fact]
    public void Encode_string_with_newline()
    {
        EncodeValue(JsonString("line1\nline2")).Should().Be(String("\"line1\\nline2\""));
    }

    [Fact]
    public void Encode_string_with_backslash()
    {
        EncodeValue(JsonString("a\\b")).Should().Be(String("\"a\\\\b\""));
    }

    /// <summary>
    /// Regression test: encoding a string containing the control character
    /// <c>\u001F</c> via <c>Json.Encode.encode 0 (Json.Encode.string "\u{001F}")</c>
    /// must produce the JSON escape sequence <c>"\u001F"</c>.
    /// <para>
    /// A defect in the expression-reduction pipeline on this branch caused the
    /// fourth nibble emitted by <c>Json.Encode.hex4</c> to be wrong, producing
    /// <c>"\u0012"</c> instead of <c>"\u001F"</c>. This is the same failure
    /// reported by scenario <c>elm-kernel-json-encode</c> step 709 in the
    /// integration tests.
    /// </para>
    /// </summary>
    [Fact]
    public void Encode_string_with_control_char_001F()
    {
        EncodeValue(JsonString("\u001F")).Should().Be(String("\"\\u001F\""));
    }

    [Fact]
    public void Diagnostic_Char_toCode_001F()
    {
        ApplyUnary(GetTestFunction("diagCharCode"), ElmValue.CharInstance(0x001F))
            .Should().Be(Integer(0x001F));
    }

    [Fact]
    public void Diagnostic_Char_toCode_001F_literal()
    {
        ApplyUnary(GetTestFunction("diagCharCodeOf001F"), Integer(0))
            .Should().Be(Integer(0x001F));
    }

    [Fact]
    public void Diagnostic_bit_and_0F_with_001F()
    {
        ApplyUnary(GetTestFunction("diagBitAnd0F"), Integer(0x001F))
            .Should().Be(ElmValue.CharInstance(0x000F));
    }

    [Fact]
    public void Diagnostic_encode_single_char_001F()
    {
        ApplyUnary(GetTestFunction("diagEncodeOneChar"), ElmValue.CharInstance(0x001F))
            .Should().Be(String("\"\\u001F\""));
    }

    [Theory]
    [InlineData(0x0001, "\\u0001")]
    [InlineData(0x000E, "\\u000E")]
    [InlineData(0x000F, "\\u000F")]
    [InlineData(0x0010, "\\u0010")]
    [InlineData(0x0011, "\\u0011")]
    [InlineData(0x0012, "\\u0012")]
    [InlineData(0x001A, "\\u001A")]
    [InlineData(0x001E, "\\u001E")]
    [InlineData(0x001F, "\\u001F")]
    public void Diagnostic_encode_single_control_char(int code, string expectedEscape)
    {
        ApplyUnary(GetTestFunction("diagEncodeOneChar"), ElmValue.CharInstance(code))
            .Should().Be(String("\"" + expectedEscape + "\""));
    }

    [Theory]
    [InlineData(0, '0')]
    [InlineData(1, '1')]
    [InlineData(9, '9')]
    [InlineData(10, 'A')]
    [InlineData(14, 'E')]
    [InlineData(15, 'F')]
    public void Diagnostic_hex_digit_for_nibble(int nibble, char expected)
    {
        ApplyUnary(GetTestFunction("diagHexNibble"), Integer(nibble))
            .Should().Be(ElmValue.CharInstance(expected));
    }

    [Fact]
    public void Diagnostic_hex_digit_for_nibble_15()
    {
        ApplyUnary(GetTestFunction("diagHexNibbleFifteen"), Integer(0))
            .Should().Be(ElmValue.CharInstance('F'));
    }

    [Theory]
    [InlineData(0, 'a')]
    [InlineData(1, 'b')]
    [InlineData(2, 'c')]
    [InlineData(7, 'z')]
    public void Diagnostic_short_chain(int n, char expected)
    {
        ApplyUnary(GetTestFunction("diagShortChain"), Integer(n))
            .Should().Be(ElmValue.CharInstance(expected));
    }

    [Theory]
    [InlineData(0, 'a')]
    [InlineData(1, 'b')]
    [InlineData(7, 'z')]
    public void Diagnostic_two_chain(int n, char expected)
    {
        ApplyUnary(GetTestFunction("diagTwoChain"), Integer(n))
            .Should().Be(ElmValue.CharInstance(expected));
    }

    [Theory]
    [InlineData(0, 'a')]
    [InlineData(1, 'b')]
    [InlineData(2, 'c')]
    [InlineData(3, 'd')]
    [InlineData(7, 'z')]
    public void Diagnostic_four_chain(int n, char expected)
    {
        ApplyUnary(GetTestFunction("diagFourChain"), Integer(n))
            .Should().Be(ElmValue.CharInstance(expected));
    }

    [Theory]
    [InlineData(0, 'a')]
    [InlineData(1, 'b')]
    [InlineData(2, 'c')]
    [InlineData(3, 'd')]
    [InlineData(4, 'e')]
    [InlineData(7, 'z')]
    public void Diagnostic_five_chain(int n, char expected)
    {
        ApplyUnary(GetTestFunction("diagFiveChain"), Integer(n))
            .Should().Be(ElmValue.CharInstance(expected));
    }

    [Fact]
    public void Encode_float_314()
    {
        EncodeValue(JsonFloat("3.14")).Should().Be(String("3.14"));
    }

    // ===== Json.Decode: decodeString int =====

    [Fact]
    public void Decode_string_int_4()
    {
        DecodeStringInt("4").Should().Be(OkOf(Integer(4)));
    }

    [Fact]
    public void Decode_string_int_42()
    {
        DecodeStringInt("42").Should().Be(OkOf(Integer(42)));
    }

    [Fact]
    public void Decode_string_int_invalid()
    {
        AssertIsErr(DecodeStringInt("1 + 2"));
    }

    [Fact]
    public void Decode_string_int_from_bool()
    {
        AssertIsErr(DecodeStringInt("true"));
    }

    // ===== Json.Decode: decodeString string =====

    [Fact]
    public void Decode_string_hello()
    {
        DecodeStringString("\"hello\"").Should().Be(OkOf(String("hello")));
    }

    [Fact]
    public void Decode_string_from_bool()
    {
        AssertIsErr(DecodeStringString("true"));
    }

    // ===== Json.Decode: decodeString bool =====

    [Fact]
    public void Decode_bool_true()
    {
        DecodeStringBool("true").Should().Be(OkOf(s_true));
    }

    [Fact]
    public void Decode_bool_from_int()
    {
        AssertIsErr(DecodeStringBool("42"));
    }

    // ===== Json.Decode: decodeString float =====

    [Fact]
    public void Decode_float_from_int()
    {
        // In the Elm runtime, toFloat on an integer value may return ElmInteger
        // since the rational representation 42/1 normalizes to an integer.
        var result = DecodeStringFloat("42");
        result.Should().Be(OkOf(Integer(42)));
    }

    [Fact]
    public void Decode_float_314()
    {
        var result = DecodeStringFloat("3.14");
        result.Should().Be(OkOf(ElmValue.ElmFloat.Convert(3.14)));
    }

    [Fact]
    public void Decode_float_from_bool()
    {
        AssertIsErr(DecodeStringFloat("true"));
    }

    // ===== Json.Decode: null =====

    [Fact]
    public void Decode_null_false()
    {
        DecodeNullBool("null").Should().Be(OkOf(s_false));
    }

    [Fact]
    public void Decode_null_42()
    {
        DecodeNullInt("null").Should().Be(OkOf(Integer(42)));
    }

    [Fact]
    public void Decode_null_from_int()
    {
        AssertIsErr(DecodeNullInt("42"));
    }

    // ===== Json.Decode: succeed =====

    [Fact]
    public void Decode_succeed_42_true()
    {
        DecodeSucceed42("true").Should().Be(OkOf(Integer(42)));
    }

    [Fact]
    public void Decode_succeed_42_array()
    {
        DecodeSucceed42("[1,2,3]").Should().Be(OkOf(Integer(42)));
    }

    // ===== Json.Decode: fail =====

    [Fact]
    public void Decode_fail_always()
    {
        AssertIsErr(DecodeFail("42"));
    }

    // ===== Json.Decode: value (replaced with parseJsonToValue) =====

    [Fact]
    public void Decode_value_passthrough()
    {
        ParseJson("true").Should().Be(OkOf(JsonBool(s_true)));
    }

    // ===== Json.Decode: nullable =====

    [Fact]
    public void Decode_nullable_int_13()
    {
        DecodeNullableInt("13").Should().Be(OkOf(JustOf(Integer(13))));
    }

    [Fact]
    public void Decode_nullable_int_42()
    {
        DecodeNullableInt("42").Should().Be(OkOf(JustOf(Integer(42))));
    }

    [Fact]
    public void Decode_nullable_int_null()
    {
        DecodeNullableInt("null").Should().Be(OkOf(s_nothing));
    }

    [Fact]
    public void Decode_nullable_int_bool()
    {
        AssertIsErr(DecodeNullableInt("true"));
    }

    // ===== Json.Decode: list =====

    [Fact]
    public void Decode_list_int()
    {
        DecodeListInt("[1,2,3]").Should().Be(OkOf(ElmList(Integer(1), Integer(2), Integer(3))));
    }

    [Fact]
    public void Decode_list_bool()
    {
        DecodeListBool("[true,false]").Should().Be(OkOf(ElmList(s_true, s_false)));
    }

    [Fact]
    public void Decode_list_empty()
    {
        DecodeListInt("[]").Should().Be(OkOf(ElmList()));
    }

    // ===== Json.Decode: field =====

    [Fact]
    public void Decode_field_x_3()
    {
        DecodeFieldInt("x", "{ \"x\": 3 }").Should().Be(OkOf(Integer(3)));
    }

    [Fact]
    public void Decode_field_x_with_y()
    {
        DecodeFieldInt("x", "{ \"x\": 3, \"y\": 4 }").Should().Be(OkOf(Integer(3)));
    }

    [Fact]
    public void Decode_field_name()
    {
        DecodeFieldString("name", "{ \"name\": \"tom\" }").Should().Be(OkOf(String("tom")));
    }

    [Fact]
    public void Decode_field_missing()
    {
        AssertIsErr(DecodeFieldInt("x", "{ \"y\": 4 }"));
    }

    // ===== Json.Decode: index =====

    [Fact]
    public void Decode_index_0()
    {
        DecodeIndexString(0, "[\"alice\",\"bob\",\"chuck\"]").Should().Be(OkOf(String("alice")));
    }

    [Fact]
    public void Decode_index_1()
    {
        DecodeIndexString(1, "[\"alice\",\"bob\",\"chuck\"]").Should().Be(OkOf(String("bob")));
    }

    [Fact]
    public void Decode_index_2()
    {
        DecodeIndexString(2, "[\"alice\",\"bob\",\"chuck\"]").Should().Be(OkOf(String("chuck")));
    }

    [Fact]
    public void Decode_index_out_of_bounds()
    {
        AssertIsErr(DecodeIndexString(3, "[\"alice\",\"bob\",\"chuck\"]"));
    }

    // ===== Json.Decode: map =====

    [Fact]
    public void Decode_map_string_length()
    {
        DecodeMapStringLength("\"hello\"").Should().Be(OkOf(Integer(5)));
    }

    // ===== Json.Decode: map2 =====

    [Fact]
    public void Decode_map2_point()
    {
        DecodeMap2Point("{ \"x\": 3, \"y\": 4 }")
            .Should().Be(OkOf(new ElmValue.ElmRecord([("x", Integer(3)), ("y", Integer(4))])));
    }

    // ===== Json.Decode: map3 =====

    [Fact]
    public void Decode_map3()
    {
        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("decodeMap3Person"),
                String("{ \"name\": \"tom\", \"age\": 42, \"height\": 180 }"),
                _profilingVm);

        value.Should().Be(
            OkOf(
                new ElmValue.ElmRecord([("age", Integer(42)), ("height", Integer(180)), ("name", String("tom"))])));

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 31
            BuildListCount: 38
            BuildListItemCount: 108
            LoopIterationCount: 18
            InstructionCount: 1_063
            PhysicalDispatchCount: 689
            SlotCopyCount: 132
            FrameCount: 30
            FrameSlotCount: 571
            LogicalFrameSlotCount: 1_022
            ArgumentSlotCount: 76
            PhysicalListBuildCount: 36
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 2
            TemplateDirectInvocationCount: 11
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 13
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    // ===== Json.Decode: andThen =====

    [Fact]
    public void Decode_andThen_version()
    {
        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("decodeAndThenVersion"),
                String("{ \"version\": 3, \"data\": \"v3-data\" }"),
                _profilingVm);

        value.Should().Be(OkOf(String("v3-data")));

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 14
            BuildListCount: 18
            BuildListItemCount: 49
            LoopIterationCount: 19
            InstructionCount: 666
            PhysicalDispatchCount: 448
            SlotCopyCount: 90
            FrameCount: 15
            FrameSlotCount: 354
            LogicalFrameSlotCount: 671
            ArgumentSlotCount: 33
            PhysicalListBuildCount: 18
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 6
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 6
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Decode_andThen_version_fail()
    {
        AssertIsErr(DecodeAndThenVersion("{ \"version\": 99 }"));
    }

    // ===== Json.Decode: oneOf =====

    [Fact]
    public void Decode_oneOf_badInt()
    {
        DecodeBadIntList("[1,2,null,4]").Should().Be(OkOf(ElmList(Integer(1), Integer(2), Integer(0), Integer(4))));
    }

    [Fact]
    public void Decode_oneOf_empty()
    {
        AssertIsErr(DecodeOneOfEmpty("42"));
    }

    [Fact]
    public void Decode_oneOf_first()
    {
        DecodeOneOfIntNull("42").Should().Be(OkOf(Integer(42)));
    }

    [Fact]
    public void Decode_oneOf_second()
    {
        DecodeOneOfIntNull("null").Should().Be(OkOf(Integer(0)));
    }

    // ===== Json.Decode: lazy =====

    [Fact]
    public void Decode_lazy_recursive()
    {
        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("decodeLazyCommentMessage"),
                String("{ \"message\": \"hello\", \"responses\": [] }"),
                _profilingVm);

        value.Should().Be(OkOf(String("hello")));

        var formattedCounts =
            EvalWorkCountersFormatting.FormatCounts(report);

        formattedCounts.ShouldBeWithDiff(
            """
            InvocationCount: 13
            BuildListCount: 20
            BuildListItemCount: 54
            LoopIterationCount: 22
            InstructionCount: 698
            PhysicalDispatchCount: 473
            SlotCopyCount: 90
            FrameCount: 14
            FrameSlotCount: 315
            LogicalFrameSlotCount: 625
            ArgumentSlotCount: 31
            PhysicalListBuildCount: 20
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 1
            TemplateDirectInvocationCount: 6
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 7
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Decode_lazy_nested()
    {
        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("decodeLazyCommentResponseCount"),
                String("{ \"message\": \"a\", \"responses\": [{ \"message\": \"b\", \"responses\": [] }] }"),
                _profilingVm);

        value.Should().Be(OkOf(Integer(1)));

        var formattedCounts =
            EvalWorkCountersFormatting.FormatCounts(report);

        formattedCounts.ShouldBeWithDiff(
            """
            InvocationCount: 32
            BuildListCount: 55
            BuildListItemCount: 152
            LoopIterationCount: 35
            InstructionCount: 1_375
            PhysicalDispatchCount: 926
            SlotCopyCount: 169
            FrameCount: 33
            FrameSlotCount: 626
            LogicalFrameSlotCount: 1_152
            ArgumentSlotCount: 81
            PhysicalListBuildCount: 55
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 2
            TemplateDirectInvocationCount: 18
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 20
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    // ===== Json.Decode: at =====

    [Fact]
    public void Decode_at_person_name()
    {
        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileBinary(
                GetTestFunction("decodeAtString"),
                ElmList(String("person"), String("name")),
                String("{ \"person\": { \"name\": \"tom\", \"age\": 42 } }"),
                _profilingVm);

        value.Should().Be(OkOf(String("tom")));

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 14
            BuildListCount: 23
            BuildListItemCount: 61
            LoopIterationCount: 16
            InstructionCount: 768
            PhysicalDispatchCount: 510
            SlotCopyCount: 118
            FrameCount: 16
            FrameSlotCount: 423
            LogicalFrameSlotCount: 843
            ArgumentSlotCount: 35
            PhysicalListBuildCount: 23
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 2
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 2
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Decode_at_person_age()
    {
        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileBinary(
                GetTestFunction("decodeAtInt"),
                ElmList(String("person"), String("age")),
                String("{ \"person\": { \"name\": \"tom\", \"age\": 42 } }"),
                _profilingVm);

        value.Should().Be(OkOf(Integer(42)));

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 15
            BuildListCount: 23
            BuildListItemCount: 61
            LoopIterationCount: 16
            InstructionCount: 773
            PhysicalDispatchCount: 514
            SlotCopyCount: 116
            FrameCount: 17
            FrameSlotCount: 434
            LogicalFrameSlotCount: 855
            ArgumentSlotCount: 37
            PhysicalListBuildCount: 23
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 2
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 2
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    // ===== Json.Decode: maybe =====

    [Fact]
    public void Decode_maybe_present()
    {
        DecodeMaybeFieldInt("age", "{ \"name\": \"tom\", \"age\": 42 }").Should().Be(OkOf(JustOf(Integer(42))));
    }

    [Fact]
    public void Decode_maybe_wrong_type()
    {
        DecodeMaybeFieldInt("name", "{ \"name\": \"tom\", \"age\": 42 }").Should().Be(OkOf(s_nothing));
    }

    [Fact]
    public void Decode_maybe_missing()
    {
        DecodeMaybeFieldInt("height", "{ \"name\": \"tom\", \"age\": 42 }").Should().Be(OkOf(s_nothing));
    }

    // ===== Json.Decode: keyValuePairs =====

    [Fact]
    public void Decode_keyValuePairs()
    {
        var result = DecodeKeyValuePairsInt("{ \"alice\": 42, \"bob\": 99 }");

        result.Should().Be(
            OkOf(
                ElmList(
                    ElmList(String("alice"), Integer(42)),
                    ElmList(String("bob"), Integer(99)))));
    }

    [Fact]
    public void Decode_keyValuePairs_empty()
    {
        DecodeKeyValuePairsInt("{}").Should().Be(OkOf(ElmList()));
    }

    // ===== Json.Decode: dict =====

    [Fact]
    public void Decode_dict_get()
    {
        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileBinary(
                GetTestFunction("decodeDictGetInt"),
                String("alice"),
                String("{ \"alice\": 42, \"bob\": 99 }"),
                _profilingVm);

        value.Should().Be(JustOf(Integer(42)));

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 30
            BuildListCount: 44
            BuildListItemCount: 141
            LoopIterationCount: 14
            InstructionCount: 1_026
            PhysicalDispatchCount: 667
            SlotCopyCount: 110
            FrameCount: 30
            FrameSlotCount: 660
            LogicalFrameSlotCount: 1_133
            ArgumentSlotCount: 74
            PhysicalListBuildCount: 42
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 8
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 10
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    [Fact]
    public void Decode_dict_size()
    {
        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("decodeDictSizeInt"),
                String("{ \"alice\": 42, \"bob\": 99 }"),
                _profilingVm);

        value.Should().Be(Integer(2));

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 28
            BuildListCount: 35
            BuildListItemCount: 111
            LoopIterationCount: 15
            InstructionCount: 966
            PhysicalDispatchCount: 624
            SlotCopyCount: 111
            FrameCount: 27
            FrameSlotCount: 591
            LogicalFrameSlotCount: 1_050
            ArgumentSlotCount: 67
            PhysicalListBuildCount: 33
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 6
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 8
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    // ===== Json.Decode: oneOrMore =====

    [Fact]
    public void Decode_oneOrMore_success()
    {
        DecodeOneOrMoreListInt("[1,2,3]").Should().Be(OkOf(ElmList(Integer(1), Integer(2), Integer(3))));
    }

    [Fact]
    public void Decode_oneOrMore_fail()
    {
        AssertIsErr(DecodeOneOrMoreListInt("[]"));
    }

    // ===== Json.Decode: string escapes =====

    [Fact]
    public void Decode_string_escape()
    {
        DecodeStringString("\"hello\\nworld\"").Should().Be(OkOf(String("hello\nworld")));
    }

    // ===== Json.Decode: nested array =====

    [Fact]
    public void Decode_nested_array()
    {
        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("decodeNestedListInt"),
                String("[[1,2],[3,4]]"),
                _profilingVm);

        value.Should().Be(
            OkOf(
                ElmList(
                    ElmList(Integer(1), Integer(2)),
                    ElmList(Integer(3), Integer(4)))));

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 33
            BuildListCount: 36
            BuildListItemCount: 103
            LoopIterationCount: 0
            InstructionCount: 736
            PhysicalDispatchCount: 492
            SlotCopyCount: 89
            FrameCount: 30
            FrameSlotCount: 619
            LogicalFrameSlotCount: 1_124
            ArgumentSlotCount: 83
            PhysicalListBuildCount: 32
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 2
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 2
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    // ===== Roundtrip: encode then decode via encodeDecodeRoundtrip =====

    [Fact]
    public void Roundtrip_encode_decode_int()
    {
        EncodeDecodeRoundtrip(JsonInt(42)).Should().Be(OkOf(JsonInt(42)));
    }

    [Fact]
    public void Roundtrip_encode_decode_string()
    {
        EncodeDecodeRoundtrip(JsonString("hello")).Should().Be(OkOf(JsonString("hello")));
    }

    [Fact]
    public void Roundtrip_encode_decode_string_empty()
    {
        EncodeDecodeRoundtrip(JsonString("")).Should().Be(OkOf(JsonString("")));
    }

    [Fact]
    public void Roundtrip_encode_decode_object()
    {
        var obj =
            JsonObject(
                JsonEntry("name", JsonString("Tom")),
                JsonEntry("age", JsonInt(42)));

        var (value, report) =
            CoreLibraryTestHelper.ApplyAndProfileUnary(
                GetTestFunction("encodeDecodeRoundtrip"),
                obj,
                _profilingVm);

        value.Should().Be(OkOf(obj));

        EvalWorkCountersFormatting.FormatCounts(report).ShouldBeWithDiff(
            """
            InvocationCount: 21
            BuildListCount: 29
            BuildListItemCount: 82
            LoopIterationCount: 19
            InstructionCount: 1_161
            PhysicalDispatchCount: 752
            SlotCopyCount: 126
            FrameCount: 22
            FrameSlotCount: 678
            LogicalFrameSlotCount: 1_226
            ArgumentSlotCount: 56
            PhysicalListBuildCount: 29
            ReifiedListBuildCount: 0
            MergeCheckCount: 0
            MergeReuseCount: 0
            ListReuseCheckCount: 0
            ListReuseCount: 0
            DeferredTemplateValueAllocationCount: 0
            TemplateDirectInvocationCount: 5
            DeferredTemplateValueMaterializationCount: 0
            TemplateConsolidatedEvalCount: 7
            ExpressionInterpreterInvocationCount: 0
            ExpressionInterpreterExpressionCount: 0
            ExpressionInterpreterLiteralCount: 0
            ExpressionInterpreterListCount: 0
            ExpressionInterpreterEvalCount: 0
            ExpressionInterpreterBuiltinCount: 0
            ExpressionInterpreterConditionalCount: 0
            ExpressionInterpreterEnvironmentCount: 0
            """);
    }

    // ===== Json.Decode: negative int =====

    [Fact]
    public void Decode_negative_int()
    {
        DecodeStringInt("-7").Should().Be(OkOf(Integer(-7)));
    }

    // ===== Json.Decode: whitespace =====

    [Fact]
    public void Decode_with_whitespace()
    {
        DecodeStringInt("  42  ").Should().Be(OkOf(Integer(42)));
    }

    // ===== Json.Decode: map2 sum =====

    [Fact]
    public void Decode_map2_sum()
    {
        DecodeMap2Sum("{ \"x\": 10, \"y\": 20 }").Should().Be(OkOf(Integer(30)));
    }

    // ===== Json.Decode: decodeValue =====

    [Fact]
    public void Decode_value_direct()
    {
        DecodeValueInt(JsonInt(42)).Should().Be(OkOf(Integer(42)));
    }

    [Fact]
    public void Decode_value_direct_string()
    {
        DecodeValueString(JsonString("hello")).Should().Be(OkOf(String("hello")));
    }

    // ===== Json.Decode: large integer =====

    [Fact]
    public void Decode_large_int()
    {
        DecodeStringInt("1000000").Should().Be(OkOf(Integer(1000000)));
    }

    // ===== Json.Decode: nested field =====

    [Fact]
    public void Decode_nested_field()
    {
        DecodeAtInt(
            ElmList(String("outer"), String("inner")),
            "{ \"outer\": { \"inner\": 99 } }")
            .Should().Be(OkOf(Integer(99)));
    }

}
