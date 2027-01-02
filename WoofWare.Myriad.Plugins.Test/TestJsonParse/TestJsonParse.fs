namespace WoofWare.Myriad.Plugins.Test

open System
open System.Collections.Generic
open System.Globalization
open System.Text.Json
open System.Text.Json.Nodes
open ConsumePlugin
open FsCheck
open FsCheck.FSharp
open Microsoft.FSharp.Reflection
open NUnit.Framework
open FsUnitTyped

[<TestFixture>]
module TestJsonParse =
    let _canSeePastExtensionMethod = ToGetExtensionMethod.thisModuleWouldClash

    [<Test>]
    let ``Single example`` () =
        let s =
            """
{
    "a": 3, "another-thing": "hello", "hi": [6, 1], "d": {"something": "oh hi"}, "g": {},
    "e": ["something", "else"], "f": []
}
"""

        let expected =
            {
                A = 3
                B = "hello"
                C = [ 6 ; 1 ]
                D =
                    {
                        Thing = "oh hi"
                    }
                E = [| "something" ; "else" |]
                F = [||]
                G = dict []
            }

        let actual = s |> JsonNode.Parse |> JsonRecordType.jsonParse
        actual |> shouldEqual expected

    [<Test>]
    let ``Single example with explicit null`` () =
        let s =
            """
{
    "a": 3, "another-thing": "hello", "hi": [6, 1], "d": {"something": "oh hi"}, "g": {"hi": null},
    "e": ["something", "else"], "f": []
}
"""

        let expected =
            {
                A = 3
                B = "hello"
                C = [ 6 ; 1 ]
                D =
                    {
                        Thing = "oh hi"
                    }
                E = [| "something" ; "else" |]
                F = [||]
                G = dict [ "hi", Nullable () ]
            }

        let actual = s |> JsonNode.Parse |> JsonRecordType.jsonParse
        actual |> shouldEqual expected

    [<Test>]
    let ``Single example, nullable provided`` () =
        let s =
            """
{
    "a": 3, "another-thing": "hello", "hi": [6, 1], "d": {"something": "oh hi"}, "g": {"hi": 3},
    "e": ["something", "else"], "f": []
}
"""

        let expected =
            {
                A = 3
                B = "hello"
                C = [ 6 ; 1 ]
                D =
                    {
                        Thing = "oh hi"
                    }
                E = [| "something" ; "else" |]
                F = [||]
                G = dict [ "hi", Nullable 3 ]
            }

        let actual = s |> JsonNode.Parse |> JsonRecordType.jsonParse
        actual |> shouldEqual expected

    [<Test>]
    let ``Inner example`` () =
        let s =
            """{
    "something": "oh hi"
}"""

        let expected =
            {
                Thing = "oh hi"
            }

        let actual = s |> JsonNode.Parse |> InnerType.jsonParse
        actual |> shouldEqual expected

    [<TestCase("thing", SomeEnum.Thing)>]
    [<TestCase("Thing", SomeEnum.Thing)>]
    [<TestCase("THING", SomeEnum.Thing)>]
    [<TestCase("blah", SomeEnum.Blah)>]
    [<TestCase("Blah", SomeEnum.Blah)>]
    [<TestCase("BLAH", SomeEnum.Blah)>]
    let ``Can deserialise enum`` (str : string, expected : SomeEnum) =
        sprintf "\"%s\"" str
        |> JsonNode.Parse
        |> SomeEnum.jsonParse
        |> shouldEqual expected

    [<Test>]
    let ``A string which is not a case of an enum is quoted in the error message`` () =
        let exc =
            Assert.Throws<exn> (fun () -> JsonNode.Parse "\"100% wrong\"" |> SomeEnum.jsonParse |> ignore<SomeEnum>)

        exc.Message |> shouldEqual "Unrecognised value for enum: 100% wrong"

    [<Test>]
    [<NonParallelizable>]
    let ``Bigints are parsed in the invariant culture`` () =
        let currentCulture = CultureInfo.CurrentCulture
        let desiredCulture = CultureInfo.CreateSpecificCulture "for-test"
        desiredCulture.NumberFormat.NegativeSign <- "!"

        CultureInfo.CurrentCulture <- desiredCulture

        try
            """{"bigNum": -3}"""
            |> JsonNode.Parse
            |> ContainsABigInt.jsonParse
            |> _.BigNum
            |> shouldEqual (bigint -3)
        finally
            CultureInfo.CurrentCulture <- currentCulture

    [<Test>]
    [<NonParallelizable>]
    let ``Dates, and numbers in strings, mean the same in every culture`` () =
        let json =
            """{
    "date": "2024-07-01",
    "time": "2024-07-01T17:54:00",
    "offset": "2024-07-01T17:54:00+01:00",
    "float": "1.5",
    "decimal": "-2.25",
    "negative": "-3",
    "flag": "true"
}"""

        let expected =
            {
                Date = DateOnly (2024, 7, 1)
                Time = DateTime (2024, 7, 1, 17, 54, 0)
                Offset = DateTimeOffset (2024, 7, 1, 17, 54, 0, TimeSpan.FromHours 1.0)
                Float = 1.5
                Decimal = -2.25m
                Negative = -3
                Flag = true
            }

        // The machine might have no data for any culture, so make one that differs from the invariant culture.
        let artificial = CultureInfo.InvariantCulture.Clone () :?> CultureInfo
        artificial.NumberFormat.NegativeSign <- "!"
        artificial.NumberFormat.NumberDecimalSeparator <- ","
        artificial.NumberFormat.NumberGroupSeparator <- "."

        let currentCulture = CultureInfo.CurrentCulture

        try
            Array.append [| artificial |] (CultureInfo.GetCultures CultureTypes.AllCultures)
            |> Array.filter (fun culture ->
                CultureInfo.CurrentCulture <- culture

                try
                    JsonNode.Parse json |> CultureSensitive.jsonParse <> expected
                with :? FormatException ->
                    true
            )
            |> Array.map (fun culture -> culture.Name)
            |> shouldBeEmpty
        finally
            CultureInfo.CurrentCulture <- currentCulture

    [<TestCase(false, false)>]
    [<TestCase(false, true)>]
    [<TestCase(true, false)>]
    [<TestCase(true, true)>]
    let ``JsonNumberHandling lets the same strings through as System.Text.Json does`` (strict : bool, lenient : bool) =
        // Each flag says whether to write that field's number as a string.
        let number (asString : bool) (n : int) : string =
            if asString then $"\"%i{n}\"" else $"%i{n}"

        let json = $"""{{"strict": %s{number strict 3}, "lenient": %s{number lenient 4}}}"""

        let tryParse (parse : string -> ContainsNumberHandling) : ContainsNumberHandling option =
            try
                parse json |> Some
            with
            | :? InvalidOperationException
            | :? JsonException -> None

        let options =
            JsonSerializerOptions (PropertyNamingPolicy = JsonNamingPolicy.CamelCase)

        let expected =
            tryParse (fun s -> JsonSerializer.Deserialize<ContainsNumberHandling> (s, options))

        expected.IsSome |> shouldEqual (not strict)

        tryParse (JsonNode.Parse >> ContainsNumberHandling.jsonParse)
        |> shouldEqual expected

    [<TestCase "none">]
    [<TestCase "short">]
    [<TestCase "full">]
    [<TestCase "three">]
    [<TestCase "constant">]
    [<TestCase "enum">]
    [<TestCase "typed">]
    [<TestCase "onlyWrites">]
    let ``A combination of JsonNumberHandling flags means the same as in System.Text.Json`` (fieldInQuotes : string) =
        let json =
            [ "short" ; "full" ; "three" ; "constant" ; "enum" ; "typed" ; "onlyWrites" ]
            |> List.mapi (fun i field ->
                if field = fieldInQuotes then
                    $"\"%s{field}\": \"%i{i}\""
                else
                    $"\"%s{field}\": %i{i}"
            )
            |> String.concat ", "
            |> fun fields -> $"{{%s{fields}}}"

        let tryParse (parse : string -> CombinedNumberHandling) : CombinedNumberHandling option =
            try
                parse json |> Some
            with
            | :? InvalidOperationException
            | :? JsonException -> None

        let options =
            JsonSerializerOptions (PropertyNamingPolicy = JsonNamingPolicy.CamelCase)

        let expected =
            tryParse (fun s -> JsonSerializer.Deserialize<CombinedNumberHandling> (s, options))

        expected.IsSome |> shouldEqual (fieldInQuotes <> "onlyWrites")

        tryParse (JsonNode.Parse >> CombinedNumberHandling.jsonParse)
        |> shouldEqual expected

    /// For each field of QuotedNumbers and QuotedNamedNumbers, an object where that field holds this string (or a list
    /// or a map of it) and the others hold something harmless.
    let private withStringInEachField (text : string) : (string * string) list =
        let quoted = JsonSerializer.Serialize<string> text

        let fields =
            [
                for name in
                    [
                        "int8"
                        "int16"
                        "int32"
                        "int64"
                        "uInt8"
                        "uInt16"
                        "uInt32"
                        "uInt64"
                        "float"
                        "float32"
                        "decimal"
                        "measured"
                        "nullable"
                    ] do
                    name, "0", quoted

                "list", "[]", $"[%s{quoted}]"
                "map", "{}", $"{{\"key\": %s{quoted}}}"
            ]

        fields
        |> List.map (fun (chosen, _, _) ->
            let json =
                fields
                |> List.map (fun (name, harmless, quoted) ->
                    $"\"%s{name}\": %s{if name = chosen then quoted else harmless}"
                )
                |> String.concat ", "

            chosen, $"{{%s{json}}}"
        )

    /// The exact value of each field. We can't compare the records themselves, because NaN doesn't equal NaN.
    let private render<'a> (record : 'a) : string list =
        FSharpValue.GetRecordFields (box record)
        |> Array.toList
        |> List.map (fun value ->
            match value with
            | :? float as value -> value.ToString ("R", CultureInfo.InvariantCulture)
            | :? float32 as value -> value.ToString ("R", CultureInfo.InvariantCulture)
            | :? (float list) as values ->
                values
                |> List.map (fun value -> value.ToString ("R", CultureInfo.InvariantCulture))
                |> String.concat ";"
            | value -> $"%A{value}"
        )

    /// Check that the parser agrees with System.Text.Json about this string in each field. Returns the names of the
    /// fields which accepted it.
    let private checkQuoted<'a> (parse : JsonNode -> 'a) (text : string) : string list =
        let options =
            JsonSerializerOptions (PropertyNamingPolicy = JsonNamingPolicy.CamelCase)

        withStringInEachField text
        |> List.choose (fun (field, json) ->
            let expected =
                try
                    JsonSerializer.Deserialize<'a> (json, options) |> Some
                with :? JsonException ->
                    None

            let actual =
                try
                    JsonNode.Parse json |> Unchecked.nonNull |> parse |> Some
                with
                | :? InvalidOperationException
                | :? FormatException
                | :? OverflowException -> None

            if Option.map render actual <> Option.map render expected then
                failwith $"%s{field}, given %A{text}: expected %A{expected}, got %A{actual}"

            expected |> Option.map (fun _ -> field)
        )

    let private numericFields =
        [
            "int8"
            "int16"
            "int32"
            "int64"
            "uInt8"
            "uInt16"
            "uInt32"
            "uInt64"
            "float"
            "float32"
            "decimal"
            "measured"
            "nullable"
            "list"
            "map"
        ]

    let private signedFields =
        numericFields |> List.filter (fun name -> not (name.StartsWith 'u'))

    let private realFields =
        [ "float" ; "float32" ; "decimal" ; "measured" ; "list" ; "map" ]

    let private floatFields = [ "float" ; "float32" ; "measured" ; "list" ]

    /// Strings which might be numbers, with the fields that accept them if `AllowReadingFromString` is set.
    let private quotedNumbers : (string * string list) list =
        [
            "1", numericFields
            "007", numericFields
            "-1", signedFields
            "+1", signedFields
            "-0", signedFields
            "1.5", realFields
            ".5", realFields
            "1.", realFields
            "-1.5e1", realFields
            "1E+2", realFields
            "1e-2", realFields
            "NaN", floatFields
            "Infinity", floatFields
            "-Infinity", floatFields
            // This is too big for anything but a float and a decimal.
            "99999999999999999999", realFields
            // This has one more digit than fits in a decimal, so it tests the rounding.
            "1.00000000000000000000000000005", realFields

            for refused in
                [
                    ""
                    " "
                    " 1"
                    "1 "
                    "1\n"
                    "1,25"
                    "1,000"
                    "1.000,5"
                    "1-"
                    "(1)"
                    "--1"
                    "0x10"
                    "1e"
                    "e1"
                    "1_000"
                    "$1"
                    "1%"
                    "nan"
                    "+Infinity"
                    "INFINITY"
                    "1e400"
                    "-1e400"
                    "\u0661"
                    "1\000"
                    "null"
                    "true"
                ] do
                refused, []
        ]

    [<Test>]
    let ``Every type of number reads the same strings as in System.Text.Json`` () =
        for text, accepting in quotedNumbers do
            (text, checkQuoted QuotedNumbers.jsonParse text)
            |> shouldEqual (text, accepting)

            let names = [ "NaN" ; "Infinity" ; "-Infinity" ]

            (text, checkQuoted QuotedNamedNumbers.jsonParse text)
            |> shouldEqual (text, (if List.contains text names then floatFields else []))

    [<Test>]
    let ``Random strings are the same numbers as in System.Text.Json`` () =
        let piece =
            [
                Gen.choose (0, 9) |> Gen.map string<int>
                Gen.choose (0, 1000000) |> Gen.map string<int>
                Gen.elements
                    [
                        "+"
                        "-"
                        "."
                        ","
                        "e"
                        "E"
                        " "
                        "\t"
                        "0x"
                        "("
                        ")"
                        "_"
                        "$"
                        "NaN"
                        "nan"
                        "Infinity"
                        "\u00a0"
                        "\u2212"
                        "\000"
                    ]
            ]
            |> Gen.oneof

        let number =
            [
                ArbMap.generate<int> ArbMap.defaults
                |> Gen.map (fun i -> i.ToString CultureInfo.InvariantCulture)
                ArbMap.generate<uint64> ArbMap.defaults
                |> Gen.map (fun i -> i.ToString CultureInfo.InvariantCulture)
                ArbMap.generate<float> ArbMap.defaults
                |> Gen.map (fun f -> f.ToString ("R", CultureInfo.InvariantCulture))
                ArbMap.generate<float> ArbMap.defaults
                |> Gen.map (fun f -> f.ToString ("N3", CultureInfo.InvariantCulture))
                ArbMap.generate<decimal> ArbMap.defaults
                |> Gen.map (fun d -> d.ToString CultureInfo.InvariantCulture)
                // Too many digits for a decimal, often ending halfway between two
                Gen.map3
                    (fun (digits : int list) (last : string) (e : int) ->
                        let digits = digits |> List.map string<int> |> String.concat ""
                        $"%s{digits.Substring (0, 1)}.%s{digits.Substring 1}%s{last}e%i{e}"
                    )
                    (Gen.choose (0, 9) |> Gen.listOfLength 29)
                    (Gen.elements [ "5" ; "50" ; "51" ; "49" ])
                    (Gen.choose (-3, 28))
                Gen.map2
                    (fun (d : int) (e : int) -> $"%i{d}.%i{abs d}e%i{e}")
                    (Gen.choose (-1000, 1000))
                    (Gen.choose (-400, 400))
            ]
            |> Gen.oneof

        let strings =
            [
                number
                Gen.listOf piece |> Gen.map (String.concat "")
                // A number with something put into it
                Gen.map3
                    (fun (number : string) (piece : string) (position : int) ->
                        number.Insert (position % (number.Length + 1), piece)
                    )
                    number
                    piece
                    (Gen.choose (0, 100))
            ]
            |> Gen.oneof

        let property (text : string) : unit =
            checkQuoted QuotedNumbers.jsonParse text |> ignore<string list>
            checkQuoted QuotedNamedNumbers.jsonParse text |> ignore<string list>

        Check.One (Config.QuickThrowOnFailure.WithMaxTest 2000, Prop.forAll (Arb.fromGen strings) property)
