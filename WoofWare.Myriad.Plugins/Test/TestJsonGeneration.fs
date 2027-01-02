namespace WoofWare.Myriad.Plugins.Test

open System
open System.IO
open System.Text.RegularExpressions
open Fantomas.FCS.Syntax
open FsCheck
open FsCheck.FSharp
open Myriad.Core
open NUnit.Framework
open FsUnitTyped
open WoofWare.Myriad.Plugins
open WoofWare.Whippet.Fantomas

/// Tests of the text which the JsonParse and JsonSerialize generators write for in-memory source.
[<TestFixture>]
module TestJsonGeneration =

    let private generators : (string * IMyriadGenerator) list =
        [
            "JsonParse", JsonParseGenerator ()
            "JsonSerialize", JsonSerializeGenerator ()
        ]

    /// Run the generator on this source, and render its output as Myriad does.
    let private generate (generator : IMyriadGenerator) (source : string) : string =
        let file = Path.GetTempFileName ()

        try
            File.WriteAllText (file, source)

            let output =
                GeneratorContext.Create (None, (fun _ -> Seq.empty), file, None, dict [])
                |> generator.Generate

            match output with
            | Output.Ast modules -> Ast.render modules |> Option.defaultValue ""
            | Output.Source source -> source
        finally
            File.Delete file

    let private recordWithAttribute (attribute : string) (fieldType : string) : string =
        $"""namespace TestMe

[<JsonParse ; JsonSerialize>]
type Foo =
    {{
        [<%s{attribute}>]
        Bar : %s{fieldType}
    }}
"""

    /// The value of an F# string literal.
    let private readLiteral (literal : string) : string =
        match Ast.parse $"module M\nlet x = %s{literal}" with
        | ParsedInput.ImplFile (ParsedImplFileInput (contents = [ SynModuleOrNamespace (decls = [ decl ]) ])) ->
            match decl with
            | SynModuleDecl.Let (_, [ SynBinding (expr = SynExpr.Const (SynConst.String (text = text), _)) ], _) -> text
            | _ -> failwith $"Not a string literal: %s{literal}"
        | _ -> failwith $"Not a string literal: %s{literal}"

    /// The literal for this string's key in the generated code.
    let private keyIn (generated : string) : string =
        let literal =
            [ "\"\"\".*?\"\"\"" ; "@\"(?:[^\"]|\"\")*\"" ; "\"(?:[^\"\\\\]|\\\\.)*\"" ]
            |> String.concat "|"

        let matched =
            Regex.Match (generated, @"node(?:\.\[|\.Add ?\(\s*\(?)(" + literal + ")", RegexOptions.Singleline)

        if not matched.Success then
            failwith $"No key found in:\n%s{generated}"

        readLiteral matched.Groups.[1].Value

    [<TestCase "| [<JsonStringEnumMemberName \"x\">] Bar = 0 | [<JsonStringEnumMemberName(\"x\")>] Baz = 1">]
    [<TestCase "| [<JsonStringEnumMemberName \"Baz\">] Bar = 0 | Baz = 1">]
    let ``Two cases of an enum with the same name from JsonStringEnumMemberName are refused`` (cases : string) =
        let exc =
            Assert.Throws<Exception> (fun () ->
                $"namespace TestMe\n\n[<JsonParse>]\ntype Foo = %s{cases}\n"
                |> generate (JsonParseGenerator ())
                |> ignore<string>
            )

        exc.Message.StartsWith (
            "The cases 'Bar' and 'Baz' of the enum 'Foo' have the same name in JSON, ",
            StringComparison.Ordinal
        )
        |> shouldEqual true

    [<Test>]
    let ``A string in JsonPropertyName keeps its value however it is written`` () =
        let awkward =
            [
                '\\'
                '"'
                '\n'
                '\t'
                '\000'
                'n'
                'b'
                'u'
                'x'
                '0'
                '4'
                ' '
                '%'
                '{'
                'é'
                '\ud83d'
            ]

        let names =
            Gen.oneof [ Gen.elements awkward ; ArbMap.generate<char> ArbMap.defaults ]
            |> Gen.listOf
            |> Gen.map (List.toArray >> String)

        let property (name : string) : unit =
            let isPlain =
                name
                |> Seq.forall (fun c -> not (Char.IsControl c) && not (Char.IsSurrogate c) && Char.IsAscii c)

            /// Every way to write `name` in a string literal, given how to write one character of it.
            let spellings (plain : char -> string) (escaped : char -> string) : string list =
                let text = String.collect plain name

                [
                    "\"" + String.collect escaped name + "\""

                    if isPlain then
                        "\"" + text.Replace("\\", "\\\\").Replace ("\"", "\\\"") + "\""
                        "@\"" + text.Replace ("\"", "\"\"") + "\""

                        if not (name.Contains "\"\"\"") && not (name.EndsWith '"') then
                            "\"\"\"" + text + "\"\"\""
                ]

            let unicode (c : char) : string = $"\\u%04x{int c}"
            let ordinary = spellings string<char> unicode

            // Check the test itself: these are all ways to write `name`.
            for spelling in ordinary do
                readLiteral spelling |> shouldEqual name

            let interpolated =
                // An interpolated string has escapes of its own for these characters.
                let doubled (otherwise : char -> string) (c : char) : string =
                    if List.contains c [ '%' ; '{' ; '}' ] then
                        $"%c{c}%c{c}"
                    else
                        otherwise c

                spellings (doubled string<char>) (doubled unicode) |> List.map ((+) "$")

            for spelling in ordinary @ interpolated do
                for generatorName, generator in generators do
                    let actual =
                        recordWithAttribute $"JsonPropertyName %s{spelling}" "int"
                        |> generate generator
                        |> keyIn

                    (generatorName, spelling, actual) |> shouldEqual (generatorName, spelling, name)

        property |> Prop.forAll (Arb.fromGen names) |> Check.QuickThrowOnFailure

    [<Test>]
    let ``Two fields with JsonExtensionData are refused`` () =
        let source =
            """namespace TestMe

[<JsonParse ; JsonSerialize>]
type Foo =
    {
        [<JsonExtensionData>]
        Bar : System.Collections.Generic.Dictionary<string, int>
        Baz : int
        [<System.Text.Json.Serialization.JsonExtensionDataAttribute>]
        Quux : System.Collections.Generic.Dictionary<string, string>
    }
"""

        for _, generator in generators do
            let exc =
                Assert.Throws<Exception> (fun () -> generate generator source |> ignore<string>)

            exc.Message
            |> shouldEqual
                "The fields 'Bar' and 'Quux' of the type 'Foo' both have [<JsonExtensionData>]. Only one field can hold the extension data."

    [<TestCase "(LITERAL)">]
    [<TestCase "(LITERAL : string)">]
    [<TestCase "(LITERAL :> string)">]
    [<TestCase "(upcast LITERAL : string)">]
    [<TestCase "(if true then LITERAL else LITERAL)">]
    [<TestCase "(Constants.start + LITERAL + (LITERAL : string))">]
    let ``A string keeps its value wherever it is in the argument of JsonPropertyName`` (argument : string) =
        for literal in [ "\"back\\\\table\"" ; "@\"back\\table\"" ; "$\"back\\\\table\"" ] do
            for name, generator in generators do
                let argumentWith (literal : string) : string = argument.Replace ("LITERAL", literal)

                let generated (argument : string) : string =
                    recordWithAttribute $"JsonPropertyName %s{argument}" "int" |> generate generator

                let actual = argumentWith literal |> generated

                // The generated code has the same literals wherever a plain string has them.
                let expected =
                    (argumentWith "\"plain\"" |> generated).Replace ("\"plain\"", "\"back\\\\table\"")

                (name, literal, String.filter (Char.IsWhiteSpace >> not) actual)
                |> shouldEqual (name, literal, String.filter (Char.IsWhiteSpace >> not) expected)

    [<TestCase "JsonConverter(typeof<MyConverter>)">]
    [<TestCase "System.Text.Json.Serialization.JsonConverterAttribute(typeof<MyConverter>)">]
    [<TestCase "JsonConverter(typeof<MyConverter<JsonStringEnumConverter>>)">]
    let ``A JsonConverter on a field is refused`` (attribute : string) =
        for _, generator in generators do
            let exc =
                Assert.Throws<Exception> (fun () ->
                    recordWithAttribute attribute "int" |> generate generator |> ignore<string>
                )

            exc.Message
            |> shouldEqual
                "[<JsonConverter>] on the field 'Bar' of the type 'Foo' is not supported: the generated code wouldn't use the converter."

    [<TestCase "JsonConverter(typeof<JsonStringEnumConverter>)">]
    [<TestCase "JsonConverter(typeof<JsonStringEnumConverter<MyEnum>>)">]
    [<TestCase "JsonConverter(typeof<System.Text.Json.Serialization.JsonStringEnumConverter>)">]
    let ``Only the parser accepts a JsonStringEnumConverter on a field`` (attribute : string) =
        let source = recordWithAttribute attribute "MyEnum"

        // The parser accepts the names of the cases anyway.
        generate (JsonParseGenerator ()) source
        |> shouldEqual (
            recordWithAttribute "SomeOtherAttribute" "MyEnum"
            |> generate (JsonParseGenerator ())
        )

        Assert.Throws<Exception> (fun () -> generate (JsonSerializeGenerator ()) source |> ignore<string>)
        |> ignore<Exception>

    [<TestCase("MyJsonPropertyName \"baz\"", "int")>]
    [<TestCase("My.OtherJsonPropertyName \"baz\"", "int")>]
    [<TestCase("MyJsonExtensionData", "System.Collections.Generic.Dictionary<string, int>")>]
    [<TestCase("MyJsonNumberHandling(JsonNumberHandling.AllowReadingFromString)", "int")>]
    [<TestCase("MyJsonIgnore", "int")>]
    [<TestCase("field : JsonIgnore", "int option")>]
    let ``An attribute which only looks like one of ours has no effect`` (attribute : string, fieldType : string) =
        for name, generator in generators do
            let actual = recordWithAttribute attribute fieldType |> generate generator

            let expected =
                recordWithAttribute "SomeOtherAttribute" fieldType |> generate generator

            (name, actual) |> shouldEqual (name, expected)

    [<TestCase("{ Bar : int ; bar : string }", "fields 'Bar' and 'bar' of 'Foo'", "\"bar\"")>]
    [<TestCase("{ Bar : int ; [<JsonPropertyName \"bar\">] Baz : string }", "fields 'Bar' and 'Baz' of 'Foo'", "\"bar\"")>]
    [<TestCase("{ [<JsonPropertyName(@\"b\\r\")>] Bar : int ; [<JsonPropertyName \"b\\\\r\">] Baz : string }",
               "fields 'Bar' and 'Baz' of 'Foo'",
               "\"b\\\\r\"")>]
    [<TestCase("{ [<JsonPropertyName(Name.X)>] Bar : int ; [<JsonPropertyName(Name.X)>] Baz : string }",
               "fields 'Bar' and 'Baz' of 'Foo'",
               "Name.X")>]
    [<TestCase("| Bar of int : int | [<JsonPropertyName \"bar\">] Baz", "cases 'Bar' and 'Baz' of 'Foo'", "\"bar\"")>]
    [<TestCase("| Baz | Bar of X : int * y : int * x : int", "fields 'X' and 'x' of 'Foo.Bar'", "\"x\"")>]
    let ``Two things with the same name in JSON are refused`` (definition : string, things : string, name : string) =
        for _, generator in generators do
            let exc =
                Assert.Throws<Exception> (fun () ->
                    $"namespace TestMe\n\n[<JsonParse ; JsonSerialize>]\ntype Foo = %s{definition}\n"
                    |> generate generator
                    |> ignore<string>
                )

            exc.Message
            |> shouldEqual
                $"The %s{things} have the same name in JSON: %s{name}. Each one needs its own name, which you can choose with [<JsonPropertyName>]."

    [<TestCase "{ Bar : int ; BAR : int }">]
    [<TestCase "{ [<JsonIgnore>] Bar : int option ; [<JsonPropertyName \"bar\">] Baz : int }">]
    [<TestCase "{ [<JsonIgnore(Condition = JsonIgnoreCondition.Always)>] Bar : int option ; [<JsonPropertyName \"bar\">] Baz : int }">]
    [<TestCase "{ Bar : int ; [<JsonPropertyName \"bar\" ; JsonExtensionData>] Rest : Dictionary<string, int> }">]
    [<TestCase "| Bar of x : int | Baz of x : int">]
    let ``Names which only look alike, or aren't in the same JSON object, are allowed`` (definition : string) =
        for _, generator in generators do
            $"namespace TestMe\n\n[<JsonParse ; JsonSerialize>]\ntype Foo = %s{definition}\n"
            |> generate generator
            |> ignore<string>

    [<TestCase("JsonPropertyName", " \"baz\"", "int")>]
    [<TestCase("System.Text.Json.Serialization.JsonPropertyName", " \"baz\"", "int")>]
    [<TestCase("JsonExtensionData", "", "System.Collections.Generic.Dictionary<string, int>")>]
    [<TestCase("JsonNumberHandling", "(JsonNumberHandling.AllowReadingFromString)", "int")>]
    let ``An attribute means the same with and without its Attribute suffix``
        (attribute : string, args : string, fieldType : string)
        =
        for name, generator in generators do
            let actual =
                recordWithAttribute $"%s{attribute}Attribute%s{args}" fieldType
                |> generate generator

            let expected =
                recordWithAttribute $"%s{attribute}%s{args}" fieldType |> generate generator

            (name, actual) |> shouldEqual (name, expected)

    let private shouldRefuse (generator : IMyriadGenerator) (source : string) (message : string) : unit =
        let exc =
            Assert.Throws<Exception> (fun () -> generate generator source |> ignore<string>)

        exc.Message |> shouldEqual message

    [<TestCase "JsonIgnore">]
    [<TestCase "System.Text.Json.Serialization.JsonIgnoreAttribute">]
    [<TestCase "JsonIgnore(Condition = JsonIgnoreCondition.Always)">]
    let ``The parser refuses to ignore a field which it has no value for`` (attribute : string) =
        shouldRefuse
            (JsonParseGenerator ())
            (recordWithAttribute attribute "string")
            "[<JsonIgnore>] on the field 'Bar' of the type 'Foo' leaves the JSON parser with no value to give to that field. Make the field an option, and it will be None; or remove the attribute, and the parser will read the field."

    [<Test>]
    let ``Conditions of JsonIgnore which we don't support are refused`` () =
        shouldRefuse
            (JsonParseGenerator ())
            (recordWithAttribute "JsonIgnore(Condition = JsonIgnoreCondition.WhenReading)" "int option")
            "[<JsonIgnore>] on the field 'Bar' of the type 'Foo' has the condition WhenReading, which the JSON parser doesn't support."

        shouldRefuse
            (JsonSerializeGenerator ())
            (recordWithAttribute "JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingDefault)" "int")
            "[<JsonIgnore>] on the field 'Bar' of the type 'Foo' has the condition WhenWritingDefault, which we only support on an option, a Nullable or a JsonNode."

    [<TestCase "JsonIgnore(Condition = Constants.condition)">]
    [<TestCase "JsonIgnore(Condition = JsonIgnoreCondition.Unknown)">]
    [<TestCase "JsonIgnore(Condition = enum 1)">]
    let ``An argument of JsonIgnore which we don't understand is refused`` (attribute : string) =
        for _, generator in generators do
            shouldRefuse
                generator
                (recordWithAttribute attribute "int option")
                "[<JsonIgnore>] on the field 'Bar' of the type 'Foo' has an argument that we don't understand. We only understand `Condition = JsonIgnoreCondition.Foo`, where `Foo` is the name of a condition."

    [<TestCase("int", true)>]
    [<TestCase("float<kg>", true)>]
    [<TestCase("byte list", true)>]
    [<TestCase("byte array", false)>]
    [<TestCase("uint8[]", false)>]
    [<TestCase("byte<kg>[]", false)>]
    [<TestCase("bool", false)>]
    [<TestCase("bool list", false)>]
    [<TestCase("int option", false)>]
    let ``JsonNumberHandling on a record is the same as on each number in it`` (fieldType : string, applies : bool) =
        let attribute = "[<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]"

        let source (onRecord : string) (onField : string) : string =
            $"""namespace TestMe

[<JsonParse ; JsonSerialize>]
%s{onRecord}
type Foo =
    {{
        %s{onField}
        Bar : %s{fieldType}
    }}
"""

        for name, generator in generators do
            let actual = source attribute "" |> generate generator
            let expected = source "" (if applies then attribute else "") |> generate generator
            (name, actual) |> shouldEqual (name, expected)

    [<Test>]
    let ``The argument of JsonNumberHandling can have its name`` () =
        for name, generator in generators do
            for argument in [ "JsonNumberHandling.AllowReadingFromString" ; "Constants.handling" ] do
                let generated (argument : string) : string =
                    recordWithAttribute $"JsonNumberHandling(%s{argument})" "int"
                    |> generate generator

                (name, generated $"handling = %s{argument}")
                |> shouldEqual (name, generated argument)

    [<TestCase("handling = JsonNumberHandling.Strict", false)>]
    [<TestCase("JsonNumberHandling.Strict", false)>]
    [<TestCase("JsonNumberHandling.Strict ||| JsonNumberHandling.AllowReadingFromString", false)>]
    // This one is a constant which has the same name as the attribute's argument.
    [<TestCase("handling ||| JsonNumberHandling.Strict", true)>]
    [<TestCase("handling", true)>]
    let ``The serializer checks for WriteAsString at runtime only if it has to`` (argument : string, checks : bool) =
        let generated =
            recordWithAttribute $"JsonNumberHandling(%s{argument})" "int"
            |> generate (JsonSerializeGenerator ())

        generated.Contains "HasFlag" |> shouldEqual checks

    [<TestCase "JsonNumberHandling">]
    [<TestCase "JsonNumberHandlingAttribute">]
    let ``Strict number handling means the same as no attribute`` (attribute : string) =
        for name, generator in generators do
            let actual =
                recordWithAttribute $"%s{attribute}(JsonNumberHandling.Strict)" "int"
                |> generate generator

            let expected = recordWithAttribute "SomeOtherAttribute" "int" |> generate generator

            (name, actual) |> shouldEqual (name, expected)
