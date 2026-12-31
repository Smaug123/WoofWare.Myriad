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

    [<TestCase("MyJsonPropertyName \"baz\"", "int")>]
    [<TestCase("My.OtherJsonPropertyName \"baz\"", "int")>]
    [<TestCase("MyJsonExtensionData", "System.Collections.Generic.Dictionary<string, int>")>]
    [<TestCase("MyJsonNumberHandling(JsonNumberHandling.AllowReadingFromString)", "int")>]
    let ``An attribute whose name only ends like one of ours has no effect`` (attribute : string, fieldType : string) =
        for name, generator in generators do
            let actual = recordWithAttribute attribute fieldType |> generate generator

            let expected =
                recordWithAttribute "SomeOtherAttribute" fieldType |> generate generator

            (name, actual) |> shouldEqual (name, expected)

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

            let spellings =
                [
                    name |> String.collect (fun c -> $"\\u%04x{int c}") |> (fun s -> $"\"%s{s}\"")

                    if isPlain then
                        "\"" + name.Replace("\\", "\\\\").Replace ("\"", "\\\"") + "\""
                        "@\"" + name.Replace ("\"", "\"\"") + "\""

                        if not (name.Contains "\"\"\"") && not (name.EndsWith '"') then
                            "\"\"\"" + name + "\"\"\""
                ]

            for spelling in spellings do
                // Check the test itself: these are all ways to write `name`.
                readLiteral spelling |> shouldEqual name

                for generatorName, generator in generators do
                    let actual =
                        recordWithAttribute $"JsonPropertyName %s{spelling}" "int"
                        |> generate generator
                        |> keyIn

                    (generatorName, spelling, actual) |> shouldEqual (generatorName, spelling, name)

        property |> Prop.forAll (Arb.fromGen names) |> Check.QuickThrowOnFailure
