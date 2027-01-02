namespace WoofWare.Myriad.Plugins.Test

open System
open System.Collections.Generic
open System.Text.Json
open System.Text.Json.Nodes
open System.Text.Json.Serialization
open FsCheck.FSharp
open Microsoft.FSharp.Reflection
open NUnit.Framework
open FsCheck
open FsUnitTyped
open ConsumePlugin

[<TestFixture>]
module TestJsonSerde =

    let uriGen : Gen<Uri> =
        gen {
            let! suffix = ArbMap.generate<int> ArbMap.defaults
            return Uri $"https://example.com/%i{suffix}"
        }

    let rec innerGen (count : int) : Gen<InnerTypeWithBoth> =
        gen {
            let! guid = ArbMap.generate<Guid> ArbMap.defaults
            let! mapKeys = Gen.listOf (ArbMap.generate<NonNull<string>> ArbMap.defaults)
            let mapKeys = mapKeys |> List.map _.Get |> List.distinct
            let! mapValues = Gen.listOfLength mapKeys.Length uriGen
            let map = List.zip mapKeys mapValues |> Map.ofList

            let! concreteDictKeys =
                if count > 0 then
                    Gen.listOf (ArbMap.generate<NonNull<string>> ArbMap.defaults)
                else
                    Gen.constant []

            let concreteDictKeys =
                concreteDictKeys
                |> List.map _.Get
                |> List.distinct
                |> fun x -> List.take (min 3 x.Length) x

            let! concreteDictValues =
                if count > 0 then
                    Gen.listOfLength concreteDictKeys.Length (innerGen (count - 1))
                else
                    Gen.constant []

            let concreteDict =
                List.zip concreteDictKeys concreteDictValues
                |> List.map KeyValuePair
                |> Dictionary

            let! readOnlyDictKeys = Gen.listOf (ArbMap.generate<NonNull<string>> ArbMap.defaults)
            let readOnlyDictKeys = readOnlyDictKeys |> List.map _.Get |> List.distinct

            let! readOnlyDictValues =
                Gen.listOfLength readOnlyDictKeys.Length (Gen.listOf (ArbMap.generate<char> ArbMap.defaults))

            let readOnlyDict = List.zip readOnlyDictKeys readOnlyDictValues |> readOnlyDict

            let! dictKeys = Gen.listOf uriGen
            let! dictValues = Gen.listOfLength dictKeys.Length (ArbMap.generate<bool> ArbMap.defaults)
            let dict = List.zip dictKeys dictValues |> dict

            return
                {
                    Thing = guid
                    Map = map
                    ReadOnlyDict = readOnlyDict
                    Dict = dict
                    ConcreteDict = concreteDict
                }
        }

    let outerGen : Gen<JsonRecordTypeWithBoth> =
        gen {
            let! a = ArbMap.generate<int> ArbMap.defaults
            let! b = ArbMap.generate<NonNull<string>> ArbMap.defaults
            let! c = Gen.listOf (ArbMap.generate<int> ArbMap.defaults)
            let! depth = Gen.choose (0, 2)
            let! d = innerGen depth
            let! e = Gen.arrayOf (ArbMap.generate<NonNull<string>> ArbMap.defaults)
            let! arr = Gen.arrayOf (ArbMap.generate<int> ArbMap.defaults)
            let! byte = ArbMap.generate ArbMap.defaults
            let! sbyte = ArbMap.generate ArbMap.defaults
            let! i = ArbMap.generate ArbMap.defaults
            let! i32 = ArbMap.generate ArbMap.defaults
            let! i64 = ArbMap.generate ArbMap.defaults
            let! u = ArbMap.generate ArbMap.defaults
            let! u32 = ArbMap.generate ArbMap.defaults
            let! u64 = ArbMap.generate ArbMap.defaults

            let! f =
                ArbMap.generate ArbMap.defaults
                |> Gen.filter (fun s -> Double.IsFinite (s / 1.0<measure>))

            let! f32 =
                ArbMap.generate ArbMap.defaults
                |> Gen.filter (fun s -> Single.IsFinite (s / 1.0f<measure>))

            let! single =
                ArbMap.generate ArbMap.defaults
                |> Gen.filter (fun s -> Single.IsFinite (s / 1.0f<measure>))

            let! intMeasureOption = ArbMap.generate ArbMap.defaults
            let! intMeasureNullable = ArbMap.generate ArbMap.defaults
            let! someEnum = Gen.choose (0, 1)
            let! timestamp = ArbMap.generate ArbMap.defaults

            return
                {
                    A = a
                    B = b.Get
                    C = c
                    D = d
                    E = e |> Array.map _.Get
                    Arr = arr
                    Byte = byte
                    Sbyte = sbyte
                    I = i
                    I32 = i32
                    I64 = i64
                    U = u
                    U32 = u32
                    U64 = u64
                    F = f
                    F32 = f32
                    Single = single
                    IntMeasureOption = intMeasureOption
                    IntMeasureNullable = intMeasureNullable
                    Enum = enum<SomeEnum> someEnum
                    Timestamp = timestamp
                    Unit = ()
                }
        }

    [<Test>]
    let ``It just works`` () =
        let property (o : JsonRecordTypeWithBoth) : bool =
            o
            |> JsonRecordTypeWithBoth.toJsonNode
            |> fun s -> s.ToJsonString ()
            |> JsonNode.Parse
            |> JsonRecordTypeWithBoth.jsonParse
            |> shouldEqual o

            true

        property |> Prop.forAll (Arb.fromGen outerGen) |> Check.QuickThrowOnFailure

    let private twoPow64 : bigint = 18446744073709551616I

    /// Generates BigIntegers across a wide magnitude range, including values far outside Int64/UInt64.
    let bigIntGen : Gen<bigint> =
        gen {
            let! isNegative = ArbMap.generate<bool> ArbMap.defaults
            let! chunks = Gen.nonEmptyListOf (ArbMap.generate<uint64> ArbMap.defaults)

            let magnitude =
                chunks |> List.fold (fun acc chunk -> acc * twoPow64 + bigint chunk) 0I

            return (if isNegative then -magnitude else magnitude)
        }

    [<Test>]
    let ``BigInteger serialises as a JSON number and roundtrips`` () =
        let property (n : bigint) : bool =
            let record =
                {
                    BigNum = n
                }

            let serialised = (ContainsABigInt.toJsonNode record).ToJsonString ()

            // A JSON number, not an object: JsonValue.Create<BigInteger> would serialise the struct's
            // public properties as an object, which is both wrong and non-roundtrippable.
            let expectedText =
                n.ToString ("D", System.Globalization.CultureInfo.InvariantCulture)

            serialised |> shouldEqual ("{\"bigNum\":" + expectedText + "}")

            JsonNode.Parse serialised |> ContainsABigInt.jsonParse |> shouldEqual record

            true

        property |> Prop.forAll (Arb.fromGen bigIntGen) |> Check.QuickThrowOnFailure

    [<TestCase(DateTimeKind.Utc)>]
    [<TestCase(DateTimeKind.Local)>]
    [<TestCase(DateTimeKind.Unspecified)>]
    let ``A DateTime roundtrips with its kind`` (kind : DateTimeKind) =
        let record =
            {
                Time = DateTime (2024, 7, 1, 17, 54, 0, 123, kind)
            }

        let actual =
            (ContainsADateTime.toJsonNode record).ToJsonString ()
            |> JsonNode.Parse
            |> ContainsADateTime.jsonParse

        actual |> shouldEqual record
        // Two `DateTime`s can be equal and differ in this.
        actual.Time.Kind |> shouldEqual kind

    [<TestCase "https://example.com/a%20">]
    [<TestCase "https://example.com/%C3%A9?a=%20b#%7E">]
    [<TestCase "relative/a%20">]
    let ``A Uri that is the key of a map keeps its escapes`` (uri : string) =
        let uri = Uri (uri, UriKind.RelativeOrAbsolute)
        let map = Dictionary ()
        map.Add (uri, 1)
        let nested = Dictionary ()
        nested.Add (uri, [ readOnlyDict [ uri, 2 ] ])

        let record =
            {
                Map = map
                Nested = nested
            }

        let node = MapsFromUri.toJsonNode record
        let written = uri.OriginalString

        node.["map"].AsObject ()
        |> Seq.map _.Key
        |> Seq.toList
        |> shouldEqual [ written ]

        node.["nested"].[written].[0].AsObject ()
        |> Seq.map _.Key
        |> Seq.toList
        |> shouldEqual [ written ]

        if uri.IsAbsoluteUri then
            let read = node.ToJsonString () |> JsonNode.Parse |> MapsFromUri.jsonParse
            read.Map.Keys |> Seq.toList |> shouldEqual [ uri ]

    let private camelCase =
        JsonSerializerOptions (PropertyNamingPolicy = JsonNamingPolicy.CamelCase)

    /// Check that the two are the same JSON: that they have the same structure and the same strings, and that their
    /// numbers are spelled in the same way.
    let private shouldBeSameJson (expected : string) (actual : JsonNode) : unit =
        // This evens out the ways to escape a character.
        let normalise (json : string) : string =
            (JsonNode.Parse json |> Unchecked.nonNull).ToJsonString ()

        actual.ToJsonString () |> normalise |> shouldEqual (normalise expected)

    [<Test>]
    let ``WriteAsString writes the same strings as System.Text.Json, and we can read them`` () =
        let gen =
            gen {
                let! int8 = ArbMap.generate<int8> ArbMap.defaults
                let! int16 = ArbMap.generate<int16> ArbMap.defaults
                let! int32 = Gen.choose (Int32.MinValue, Int32.MaxValue)
                let! int64 = ArbMap.generate<int64> ArbMap.defaults
                let! uint8 = ArbMap.generate<uint8> ArbMap.defaults
                let! uint16 = ArbMap.generate<uint16> ArbMap.defaults
                let! uint32 = ArbMap.generate<uint32> ArbMap.defaults
                let! uint64 = ArbMap.generate<uint64> ArbMap.defaults
                // This includes NaN and the infinities.
                let! float = ArbMap.generate<float> ArbMap.defaults
                let! float32 = ArbMap.generate<float32> ArbMap.defaults
                let! decimal = ArbMap.generate<decimal> ArbMap.defaults
                let! measured = ArbMap.generate<float> ArbMap.defaults
                let! nullable = Gen.elements [ Nullable () ; Nullable int32 ]
                let! list = ArbMap.generate<float list> ArbMap.defaults
                let! array = ArbMap.generate<int array> ArbMap.defaults
                let! map = ArbMap.generate<decimal list> ArbMap.defaults
                let! dictionary = ArbMap.generate<int list> ArbMap.defaults

                let keyed (values : 'a list) : (string * 'a) list =
                    values |> List.mapi (fun i value -> $"key%i{i}", value)

                return
                    {
                        Int8 = int8
                        Int16 = int16
                        Int32 = int32
                        Int64 = int64
                        UInt8 = uint8
                        UInt16 = uint16
                        UInt32 = uint32
                        UInt64 = uint64
                        Float = float
                        Float32 = float32
                        Decimal = decimal
                        Measured = measured * 1.0<measure>
                        Nullable = nullable
                        List = list
                        Array = array
                        Map = keyed map |> Map.ofList
                        Dictionary = keyed dictionary |> dict |> Dictionary
                    }
            }

        let property (value : WrittenAsStrings) : unit =
            let actual = WrittenAsStrings.toJsonNode value
            let expected = JsonSerializer.Serialize (value, camelCase)
            shouldBeSameJson expected actual

            // System.Text.Json refuses to read these strings unless we add another flag, but we do read them. Compare
            // the results as JSON, because a NaN and a Dictionary have no useful equality.
            WrittenAsStrings.jsonParse actual
            |> WrittenAsStrings.toJsonNode
            |> shouldBeSameJson expected

        Check.One (Config.QuickThrowOnFailure.WithMaxTest 1000, Prop.forAll (Arb.fromGen gen) property)

        // Make sure that we try the extremes.
        for float in
            [
                0.0
                -0.0
                Double.MaxValue
                Double.MinValue
                Double.Epsilon
                1e15
                1e16
                1e-5
                nan
                infinity
                -infinity
            ] do
            Gen.sample 1 gen
            |> Array.iter (fun value ->
                { value with
                    Float = float
                    Float32 = float32<float> float
                }
                |> property
            )

    [<Test>]
    let ``WriteAsString reaches inside options, and leaves alone what is not a number`` () =
        let value =
            {
                Option = Some 1
                Nested = Some (Map.ofList [ "key", [ Some 2 ; None ] ])
                BigInt = 3I
                Flag = true
                Text = "text"
            }

        let node = OptionsWrittenAsStrings.toJsonNode value

        node
        |> shouldBeSameJson
            """{"option": "1", "nested": {"key": ["2", null]}, "bigInt": 3, "flag": true, "text": "text"}"""

        OptionsWrittenAsStrings.jsonParse node |> shouldEqual value

        let empty =
            { value with
                Option = None
                Nested = None
            }

        OptionsWrittenAsStrings.toJsonNode empty
        |> OptionsWrittenAsStrings.jsonParse
        |> shouldEqual empty

    /// The names of the fields which `parse` can still read when we swap `"1"` and `1` in that field alone.
    let private fieldsWhichReadEither (node : JsonNode) (parse : JsonNode -> unit) : string list =
        let original = node.ToJsonString ()

        let rec swap (node : JsonNode | null) : JsonNode | null =
            match node with
            | :? JsonArray as array -> JsonArray (array |> Seq.map swap |> Seq.toArray) :> JsonNode
            | :? JsonObject as object ->
                let result = JsonObject ()

                for KeyValue (key, value) in object do
                    result.Add (key, swap value)

                result :> JsonNode
            | null -> null
            | value ->
                match value.GetValueKind () with
                | JsonValueKind.Number -> JsonValue.Create<string> (value.ToJsonString ()) :> JsonNode | null
                | JsonValueKind.String ->
                    match value.GetValue<string> () |> Int32.TryParse with
                    | true, number -> JsonValue.Create<int> number :> JsonNode | null
                    | false, _ -> value.DeepClone ()
                | _ -> value.DeepClone ()

        node.AsObject ()
        |> Seq.map _.Key
        |> Seq.toList
        |> List.filter (fun field ->
            let node = (JsonNode.Parse original |> Unchecked.nonNull).AsObject ()
            let swapped = swap node.[field]
            node.[field] <- swapped

            if node.ToJsonString () = original then
                false
            else

            try
                JsonNode.Parse (node.ToJsonString ()) |> Unchecked.nonNull |> parse
                true
            with
            | :? InvalidOperationException
            | :? JsonException -> false
        )

    [<Test>]
    let ``A record's number handling applies to the same fields as in System.Text.Json`` () =
        let value : NumberHandlingOfRecord =
            {
                Number = 1
                Float = 2.0
                Measured = 3.0<measure>
                Nullable = Nullable 4
                List = [ 5 ]
                Array = [| 6.0f |]
                NullableList = [ Nullable 7L ; Nullable () ]
                Map = Map.ofList [ "key", 8uy ]
                Dictionary = Dictionary (dict [ "key", 9 ])
            }

        let node = NumberHandlingOfRecord.toJsonNode value
        node |> shouldBeSameJson (JsonSerializer.Serialize (value, camelCase))

        NumberHandlingOfRecord.jsonParse node
        |> NumberHandlingOfRecord.toJsonNode
        |> shouldBeSameJson (node.ToJsonString ())

        let reads =
            fieldsWhichReadEither node (NumberHandlingOfRecord.jsonParse >> ignore<NumberHandlingOfRecord>)

        reads
        |> shouldEqual (
            fieldsWhichReadEither
                node
                (fun node ->
                    JsonSerializer.Deserialize<NumberHandlingOfRecord> (node, camelCase)
                    |> ignore<NumberHandlingOfRecord>
                )
        )

        reads |> shouldEqual (node.AsObject () |> Seq.map _.Key |> Seq.toList)

    [<Test>]
    let ``A record's number handling doesn't apply to some fields, as in System.Text.Json`` () =
        let value : NumberHandlingOfFields =
            {
                Strict = 1
                Reading = 2
                Option = Some 3
                OptionList = [ Some 4 ]
                ListOption = Some [ 5 ]
                ListList = [ [ 6 ] ]
                ListMap = Map.ofList [ "key", [ 7 ] ]
                Record =
                    {
                        Header = "header"
                        Value = "value"
                    }
                Flag = true
                Text = "text"
            }

        let node = NumberHandlingOfFields.toJsonNode value
        node |> shouldBeSameJson (JsonSerializer.Serialize (value, camelCase))
        NumberHandlingOfFields.jsonParse node |> shouldEqual value

        let reads =
            fieldsWhichReadEither node (NumberHandlingOfFields.jsonParse >> ignore<NumberHandlingOfFields>)

        reads
        |> shouldEqual (
            fieldsWhichReadEither
                node
                (fun node ->
                    JsonSerializer.Deserialize<NumberHandlingOfFields> (node, camelCase)
                    |> ignore<NumberHandlingOfFields>
                )
        )

        reads |> shouldEqual [ "reading" ]

    [<Test>]
    let ``Only WriteAsString makes us write a number as a string`` () =
        let value : NumberHandlingWhenWriting =
            {
                Strict = 1
                Reading = 2
                ReadingAndNamed = 3
                Combined = 4
                ConstantStrings = 5
                ConstantNumbers = 6
                ConstantAndName = 7
                Enum = [ 8 ]
                Named = 9
                NamedConstant = 10
            }

        NumberHandlingWhenWriting.toJsonNode value
        |> shouldBeSameJson (JsonSerializer.Serialize (value, camelCase))

    [<Test>]
    let ``Combined flags roundtrip`` () =
        for a in [ 1.5 ; 1e300 ; infinity ; -0.0 ] do
            let value : CombinedRoundTrip =
                {
                    A = a
                    B = [ 1 ; -2 ]
                }

            let node = CombinedRoundTrip.toJsonNode value
            node.ToJsonString().Contains "\"b\":[\"1\",\"-2\"]" |> shouldEqual true
            CombinedRoundTrip.jsonParse node |> shouldEqual value

    [<Test>]
    let ``Collections inside collections roundtrip`` () =
        let time = DateTimeOffset (2024, 7, 1, 17, 54, 0, TimeSpan.FromHours 1.0)

        let record =
            {
                Offsets = [ time ]
                NullablesInLists = [ [ Nullable 1 ; Nullable () ] ; [] ]
                NullablesInMaps = Map.ofList [ "a", [ Nullable () ; Nullable 2 ] ]
                OptionalOffsets = Some [ time ]
                NullableOffset = Nullable time
                NullableOffsets = [ Nullable time ; Nullable () ]
                NullableEnum = Nullable SomeEnum.Blah
                NullableBigInt = Nullable 3I
                Deep = [| Map.ofList [ "b", [ Some time ; None ] ] |]
            }

        (NestedCollections.toJsonNode record).ToJsonString ()
        |> JsonNode.Parse
        |> NestedCollections.jsonParse
        |> shouldEqual record

    [<Test>]
    let ``Serialising a JsonNode field clones it rather than re-parenting the input`` () =
        let payload = JsonNode.Parse """{"x":1}"""

        // The node already has a parent, and JsonObject.Add refuses to re-parent an owned node.
        // Serialisation must clone the node instead of moving it into the output.
        let holder = System.Text.Json.Nodes.JsonObject ()
        holder.Add ("held", payload)

        let record =
            {
                Payload = payload
            }

        (ContainsAJsonNode.toJsonNode record).ToJsonString ()
        |> shouldEqual """{"payload":{"x":1}}"""

        // The input node is untouched: still parented under `holder`, and serialisable again.
        Object.ReferenceEquals (payload.Parent, holder) |> shouldEqual true

        (ContainsAJsonNode.toJsonNode record).ToJsonString ()
        |> shouldEqual """{"payload":{"x":1}}"""

    [<Test>]
    let ``Single example of big record`` () =
        let guid = Guid.Parse "dfe24db5-9f8d-447b-8463-4c0bcf1166d5"

        let data =
            {
                A = 3
                B = "hello!"
                C = [ 1 ; -9 ]
                D =
                    {
                        Thing = guid
                        Map = Map.ofList []
                        ReadOnlyDict = readOnlyDict []
                        Dict = dict []
                        ConcreteDict = Dictionary ()
                    }
                E = [| "I'm-a-string" |]
                Arr = [| -18883 ; 9100 |]
                Byte = 87uy<measure>
                Sbyte = 89y<measure>
                I = 199993345<measure>
                I32 = -485832<measure>
                I64 = -13458625689L<measure>
                U = 458582u<measure>
                U32 = 857362147u<measure>
                U64 = 1234567892123414596UL<measure>
                F = 8833345667.1<measure>
                F32 = 1000.98f<measure>
                Single = 0.334f<measure>
                IntMeasureOption = Some 981<measure>
                IntMeasureNullable = Nullable -883<measure>
                Enum = enum<SomeEnum> 1
                Timestamp = DateTimeOffset (2024, 07, 01, 17, 54, 00, TimeSpan.FromHours 1.0)
                Unit = ()
            }

        let expected =
            """{
    "a": 3,
    "b": "hello!",
    "c": [1, -9],
    "d": {
      "it\u0027s-a-me": "dfe24db5-9f8d-447b-8463-4c0bcf1166d5",
      "map": {},
      "readOnlyDict": {},
      "dict": {},
      "concreteDict": {}
    },
    "e": ["I\u0027m-a-string"],
    "arr": [-18883, 9100],
    "byte": 87,
    "sbyte": 89,
    "i": 199993345,
    "i32": -485832,
    "i64": -13458625689,
    "u": 458582,
    "u32": 857362147,
    "u64": 1234567892123414596,
    "f": 8833345667.1,
    "f32": 1000.98,
    "single": 0.334,
    "intMeasureOption": 981,
    "intMeasureNullable": -883,
    "enum": 1,
    "timestamp": "2024-07-01T17:54:00.0000000\u002B01:00",
    "unit": {}
}
"""
            |> fun s -> s.ToCharArray ()
            |> Array.filter (fun c -> not (Char.IsWhiteSpace c))
            |> fun s -> new String (s)

        JsonRecordTypeWithBoth.toJsonNode(data).ToJsonString () |> shouldEqual expected
        JsonRecordTypeWithBoth.jsonParse (JsonNode.Parse expected) |> shouldEqual data

    [<Test>]
    let ``Guids are treated just like strings`` () =
        let guidStr = "b1e7496e-6e79-4158-8579-a01de355d3b2"
        let guid = Guid.Parse guidStr

        let node =
            {
                Thing = guid
                Map = Map.empty
                ReadOnlyDict = readOnlyDict []
                Dict = dict []
                ConcreteDict = Dictionary ()
            }
            |> InnerTypeWithBoth.toJsonNode

        node.ToJsonString ()
        |> shouldEqual (
            sprintf """{"it\u0027s-a-me":"%s","map":{},"readOnlyDict":{},"dict":{},"concreteDict":{}}""" guidStr
        )

    type Generators =
        static member TestCase () =
            { new Arbitrary<InnerTypeWithBoth>() with
                override x.Generator = innerGen 5
            }

    let sanitiseInner (r : InnerTypeWithBoth) : InnerTypeWithBoth =
        {
            Thing = r.Thing
            Map = r.Map
            ReadOnlyDict = r.ReadOnlyDict
            Dict = r.Dict
            ConcreteDict = r.ConcreteDict
        }

    let sanitiseRec (r : JsonRecordTypeWithBoth) : JsonRecordTypeWithBoth =
        { r with
            B = if isNull r.B then "<null>" else r.B
            C =
                if Object.ReferenceEquals (r.C, (null : obj)) then
                    []
                else
                    r.C
            D = sanitiseInner r.D
            E = if isNull r.E then [||] else r.E
            Arr =
                if Object.ReferenceEquals (r.Arr, (null : obj)) then
                    [||]
                else
                    r.Arr
        }

    let duGen =
        gen {
            let! case = Gen.choose (0, 2)

            match case with
            | 0 -> return FirstDu.EmptyCase
            | 1 ->
                let! s = ArbMap.generate<NonNull<string>> ArbMap.defaults
                return FirstDu.Case1 s.Get
            | 2 ->
                let! i = ArbMap.generate<int> ArbMap.defaults
                let! record = outerGen
                return FirstDu.Case2 (record, i)
            | _ -> return failwith $"unexpected: %i{case}"
        }

    [<Test>]
    let ``Discriminated union works`` () =
        let property (du : FirstDu) : unit =
            du
            |> FirstDu.toJsonNode
            |> fun s -> s.ToJsonString ()
            |> JsonNode.Parse
            |> FirstDu.jsonParse
            |> shouldEqual du

        property |> Prop.forAll (Arb.fromGen duGen) |> Check.QuickThrowOnFailure

    [<Test>]
    let ``DU generator covers all cases`` () =
        let cases = FSharpType.GetUnionCases typeof<FirstDu>
        let counts = Array.zeroCreate<int> cases.Length

        let decompose = FSharpValue.PreComputeUnionTagReader typeof<FirstDu>

        let mutable i = 0

        let property (du : FirstDu) =
            let tag = decompose du
            counts.[tag] <- counts.[tag] + 1
            i <- i + 1
            true

        Check.One (Config.Quick, Prop.forAll (Arb.fromGen duGen) property)

        for i in counts do
            i |> shouldBeGreaterThan 0

    [<Test>]
    let ``Backslashes, quotes and control characters in JSON names are kept`` () =
        let value =
            {
                Regular = 1
                Verbatim = 2
                Triple = 3
                LineBreak = 4
                Sum = 5
                Typed = 6
                Conditional = 7
                Interpolated = 8
                ``field\name`` = 9
            }

        // System.Text.Json reads the attributes at runtime, so it has the names that the source gives.
        let expected = JsonSerializer.Serialize value

        (AwkwardJsonNames.toJsonNode value).ToJsonString () |> shouldEqual expected

        JsonNode.Parse expected |> AwkwardJsonNames.jsonParse |> shouldEqual value

    [<Test>]
    let ``Backslashes in the names of a union's cases and fields are kept`` () =
        let value = AwkwardJsonCase.Case 3
        let expected = """{"type":"back\\table","data":{"some\\name":3}}"""

        (AwkwardJsonCase.toJsonNode value).ToJsonString () |> shouldEqual expected
        JsonNode.Parse expected |> AwkwardJsonCase.jsonParse |> shouldEqual value

    [<Test>]
    let ``Cases of an enum which differ only in capitals are told apart as System.Text.Json does`` () =
        let options = JsonSerializerOptions ()
        JsonStringEnumConverter () |> options.Converters.Add

        for name in [ "Metre" ; "metre" ; "METRE" ; "mEtRe" ; "Second" ; "second" ; "SECOND" ] do
            let node = JsonValue.Create<string> name |> Unchecked.nonNull

            (name, EnumWithCapitals.jsonParse node)
            |> shouldEqual (name, JsonSerializer.Deserialize<EnumWithCapitals> (node, options))

    [<Test>]
    let ``Backslashes in the names of an enum's cases are kept`` () =
        JsonNode.Parse "\"back\\\\table\""
        |> AwkwardJsonEnum.jsonParse
        |> shouldEqual AwkwardJsonEnum.``back\table``

    let dict<'a, 'b when 'a : equality> (xs : ('a * 'b) seq) : Dictionary<'a, 'b> =
        let result = Dictionary ()

        for k, v in xs do
            result.Add (k, v)

        result

    let inline makeJsonArr< ^t, ^u when ^u : (static member op_Implicit : ^t -> JsonNode) and ^u :> JsonNode>
        (arr : ^t seq)
        : JsonNode
        =
        let result = JsonArray ()

        for a in arr do
            result.Add a

        result :> JsonNode

    let normalise (d : Dictionary<'a, 'b>) : ('a * 'b) list =
        d |> Seq.map (fun (KeyValue (a, b)) -> a, b) |> Seq.toList |> List.sortBy fst

    [<Test>]
    let ``JsonStringEnumMemberName gives the same names to an enum's cases as in System.Text.Json`` () =
        let options = JsonSerializerOptions ()
        JsonStringEnumConverter () |> options.Converters.Add

        let tryParse (parse : unit -> RenamedEnum) : RenamedEnum option =
            try
                parse () |> Some
            with _ ->
                None

        let names =
            [
                "first-case"
                "first"
                "second"
                "back\\table"
                "third"
                EnumNames.Constant
                "fourth"
                "fifth"
                "sixth"
                "other"
            ]
            |> List.collect (fun name ->
                [
                    name
                    name.ToUpperInvariant ()
                    $"%c{Char.ToUpperInvariant name.[0]}%s{name.[1..]}"
                ]
            )

        let actual =
            names
            |> List.choose (fun name ->
                let node () =
                    JsonValue.Create<string> name |> Unchecked.nonNull

                let actual = tryParse (fun () -> RenamedEnum.jsonParse (node ()))

                let expected =
                    tryParse (fun () -> JsonSerializer.Deserialize<RenamedEnum> (node (), options))

                (name, actual) |> shouldEqual (name, expected)
                actual
            )

        // Check the test itself: some names mean each case.
        actual
        |> List.distinct
        |> List.sort
        |> shouldEqual (Enum.GetValues<RenamedEnum> () |> Array.toList)

    [<Test>]
    let ``Can collect extension data`` () =
        let str =
            """{
    "message": { "header": "hi", "value": "bye" },
    "something": 3,
    "arr": ["egg", "toast"],
    "str": "whatnot"
}"""
            |> JsonNode.Parse

        let expected =
            {
                Rest =
                    [
                        "something", JsonNode.op_Implicit 3
                        "arr", makeJsonArr [| "egg" ; "toast" |]
                        "str", JsonNode.op_Implicit "whatnot"
                    ]
                    |> dict
                Message =
                    Some
                        {
                            Header = "hi"
                            Value = "bye"
                        }
            }

        let actual = CollectRemaining.jsonParse str

        actual.Message |> shouldEqual expected.Message

        normalise actual.Rest
        |> List.map (fun (k, v) -> k, v.ToJsonString ())
        |> shouldEqual (normalise expected.Rest |> List.map (fun (k, v) -> k, v.ToJsonString ()))

    [<Test>]
    let ``Can write out extension data`` () =
        let expected =
            """{"message":{"header":"hi","value":"bye"},"something":3,"arr":["egg","toast"],"str":"whatnot"}"""

        let toWrite =
            {
                Rest =
                    [
                        "something", JsonNode.op_Implicit 3
                        "arr", makeJsonArr [| "egg" ; "toast" |]
                        "str", JsonNode.op_Implicit "whatnot"
                    ]
                    |> dict
                Message =
                    Some
                        {
                            Header = "hi"
                            Value = "bye"
                        }
            }

        let actual = CollectRemaining.toJsonNode toWrite |> fun s -> s.ToJsonString ()

        actual |> shouldEqual expected

    [<Test>]
    let ``Nullable-valued extension data writes None as JSON null`` () =
        let toWrite =
            {
                Rest = [ "present", Some 3 ; "absent", None ] |> dict
            }

        // A None value must become a JSON null; without Option.toObj the Option<JsonNode>
        // couldn't even be handed to JsonObject.Add.
        CollectRemainingNullable.toJsonNode(toWrite).ToJsonString ()
        |> shouldEqual """{"present":3,"absent":null}"""

    [<Test>]
    let ``None and an empty Nullable inside a collection or a union are null in JSON`` () =
        let node =
            {
                OptionList = [ Some 1 ; None ]
                OptionArray = [| None ; Some "a" |]
                NullableList = [ Nullable () ; Nullable 2 ]
                NullableArray = [| Nullable 3 ; Nullable () |]
                OptionMap = Map.ofList [ "x", Some 4 ; "y", None ]
                NullableMap = Map.ofList [ "x", Nullable () ; "y", Nullable 5 ]
                Records = [ None ]
                Nested = [ Some [ None ] ; None ]
            }
            |> CollectionsOfNullable.toJsonNode

        node.ToJsonString ()
        |> shouldEqual
            """{"optionList":[1,null],"optionArray":[null,"a"],"nullableList":[null,2],"nullableArray":[3,null],"optionMap":{"x":4,"y":null},"nullableMap":{"x":null,"y":5},"records":[null],"nested":[[null],null]}"""

        // The elements are ordinary JSON numbers, not F# options wrapped in a JsonValue.
        node.["optionList"].[0].GetValue<int> () |> shouldEqual 1

        (UnionOfNullable.NullableCase (Some 1, Nullable (), None)
         |> UnionOfNullable.toJsonNode)
            .ToJsonString ()
        |> shouldEqual """{"type":"nullableCase","data":{"option":1,"nullable":null,"record":null}}"""

        let extensionData : CollectRemainingSystemNullable =
            {
                Others = dict [ "x", Nullable 1 ; "y", Nullable () ]
            }

        (CollectRemainingSystemNullable.toJsonNode extensionData).ToJsonString ()
        |> shouldEqual """{"x":1,"y":null}"""

    [<Test>]
    let ``Collections of options and nullables round-trip`` () =
        let int = ArbMap.generate<int> ArbMap.defaults
        let string = ArbMap.generate<NonNull<string>> ArbMap.defaults |> Gen.map _.Get
        let nullable = int |> Gen.optionOf |> Gen.map Option.toNullable

        let headerAndValue =
            Gen.map2
                (fun header value ->
                    {
                        Header = header
                        Value = value
                    }
                )
                string
                string

        let values =
            gen {
                let! optionList = Gen.listOf (Gen.optionOf int)
                let! optionArray = Gen.arrayOf (Gen.optionOf string)
                let! nullableList = Gen.listOf nullable
                let! nullableArray = Gen.arrayOf nullable
                let! keys = Gen.listOf string |> Gen.map List.distinct
                let! optionValues = Gen.listOfLength keys.Length (Gen.optionOf int)
                let! nullableValues = Gen.listOfLength keys.Length nullable
                let! records = Gen.listOf (Gen.optionOf headerAndValue)
                let! nested = Gen.listOf (Gen.optionOf (Gen.listOf (Gen.optionOf int)))

                return
                    {
                        OptionList = optionList
                        OptionArray = optionArray
                        NullableList = nullableList
                        NullableArray = nullableArray
                        OptionMap = List.zip keys optionValues |> Map.ofList
                        NullableMap = List.zip keys nullableValues |> Map.ofList
                        Records = records
                        Nested = nested
                    }
            }

        let property (value : CollectionsOfNullable) : unit =
            let node = CollectionsOfNullable.toJsonNode value

            // Both the node itself and its text must parse.
            node |> CollectionsOfNullable.jsonParse |> shouldEqual value

            node.ToJsonString ()
            |> JsonNode.Parse
            |> CollectionsOfNullable.jsonParse
            |> shouldEqual value

        property |> Prop.forAll (Arb.fromGen values) |> Check.QuickThrowOnFailure

    [<Test>]
    let ``A union with options and nullables round-trips`` () =
        for value in
            [
                UnionOfNullable.NullableCase (Some 1, Nullable (), None)
                UnionOfNullable.NullableCase (
                    None,
                    Nullable 2,
                    Some
                        {
                            Header = "a"
                            Value = "b"
                        }
                )
            ] do
            value
            |> UnionOfNullable.toJsonNode
            |> UnionOfNullable.jsonParse
            |> shouldEqual value

    [<Test>]
    let ``A null in a list of non-nullable elements is still an error`` () =
        let node =
            """{"a":1,"another-thing":"","hi":[null],"d":{"something":""},"e":[],"f":[],"g":{}}"""
            |> JsonNode.Parse

        let exc =
            Assert.Throws<ArgumentNullException> (fun () -> JsonRecordType.jsonParse node |> ignore<JsonRecordType>)

        exc.ParamName |> shouldEqual "elt"

    [<Test>]
    let ``Can collect extension data, nested`` () =
        let str =
            """{
  "thing": 99,
  "baz": -123,
  "remaining": {
    "message": { "header": "hi", "value": "bye" },
    "something": 3,
    "arr": ["egg", "toast"],
    "str": "whatnot"
  }
}"""
            |> JsonNode.Parse

        let expected : OuterCollectRemaining =
            {
                Remaining =
                    {
                        Message =
                            Some
                                {
                                    Header = "hi"
                                    Value = "bye"
                                }
                        Rest =
                            [
                                "something", JsonNode.op_Implicit 3
                                "arr", makeJsonArr [| "egg" ; "toast" |]
                                "str", JsonNode.op_Implicit "whatnot"
                            ]
                            |> dict
                    }
                Others = [ "thing", 99 ; "baz", -123 ] |> dict
            }

        let actual = OuterCollectRemaining.jsonParse str

        normalise actual.Others |> shouldEqual (normalise expected.Others)

        let actual = actual.Remaining
        let expected = expected.Remaining

        actual.Message |> shouldEqual expected.Message

        normalise actual.Rest
        |> List.map (fun (k, v) -> k, v.ToJsonString ())
        |> shouldEqual (normalise expected.Rest |> List.map (fun (k, v) -> k, v.ToJsonString ()))

    [<Test>]
    let ``Can write out extension data, nested`` () =
        let expected =
            """{"thing":99,"baz":-123,"remaining":{"message":{"header":"hi","value":"bye"},"something":3,"arr":["egg","toast"],"str":"whatnot"}}"""

        let toWrite : OuterCollectRemaining =
            {
                Others = [ "thing", 99 ; "baz", -123 ] |> dict
                Remaining =
                    {
                        Rest =
                            [
                                "something", JsonNode.op_Implicit 3
                                "arr", makeJsonArr [| "egg" ; "toast" |]
                                "str", JsonNode.op_Implicit "whatnot"
                            ]
                            |> dict
                        Message =
                            Some
                                {
                                    Header = "hi"
                                    Value = "bye"
                                }
                    }
            }

        let actual = OuterCollectRemaining.toJsonNode toWrite |> fun s -> s.ToJsonString ()

        actual |> shouldEqual expected

    [<Test>]
    let ``JsonIgnore leaves out the same fields as System.Text.Json does`` ([<Values>] isNull : bool) =
        let option = if isNull then None else Some 0
        let nullable = if isNull then Nullable () else Nullable 0

        let node () =
            if isNull then
                Unchecked.defaultof<JsonNode>
            else
                JsonNode.Parse "0" |> Unchecked.nonNull

        let value : IgnoredWhenWriting =
            {
                Ignored = "secret"
                Always = 1
                Never = option
                Writing = 2
                Reading = 3
                NullOption = option
                NullNullable = nullable
                NullNode = node ()
                NullList = []
                NullString = if isNull then Unchecked.defaultof<string> else ""
                DefaultOption = option
                DefaultNullable = nullable
                DefaultNode = node ()
            }

        let expected = JsonSerializer.Serialize (value, camelCase)

        (IgnoredWhenWriting.toJsonNode value).ToJsonString () |> shouldEqual expected

    [<Test>]
    let ``Every field of a record can be ignored`` () =
        ({
            Secret = Some "secret"
            Callback = Some id
         }
         |> EverythingIgnored.toJsonNode)
            .ToJsonString ()
        |> shouldEqual "{}"

        let parsed =
            JsonNode.Parse """{"secret": "secret"}""" |> EverythingIgnored.jsonParse

        parsed.Secret |> shouldEqual None
        parsed.Callback.IsNone |> shouldEqual true

        for notAnObject in [ "[]" ; "3" ] do
            Assert.Throws<InvalidOperationException> (fun () ->
                JsonNode.Parse notAnObject
                |> EverythingIgnored.jsonParse
                |> ignore<EverythingIgnored>
            )
            |> ignore<InvalidOperationException>

    [<Test>]
    let ``JsonIgnore makes the parser ignore the same fields as System.Text.Json does`` ([<Values>] isPresent : bool) =
        let json =
            [
                if isPresent then
                    "\"ignored\": 3, \"ignoredNullable\": \"wrong type\", \"null\": 4, \"default\": 5"

                "\"never\": 1, \"writing\": 2"
            ]
            |> String.concat ", "
            |> fun fields -> $"{{%s{fields}}}"

        let expected : IgnoredWhenReading =
            {
                Ignored = None
                IgnoredNullable = Nullable ()
                Never = 1
                Writing = 2
                Null = if isPresent then Some 4 else None
                Default = if isPresent then Some 5 else None
            }

        JsonSerializer.Deserialize<IgnoredWhenReading> (json, camelCase)
        |> shouldEqual expected

        JsonNode.Parse json |> IgnoredWhenReading.jsonParse |> shouldEqual expected

    [<Test>]
    let ``An ignored field is not extension data`` () =
        let parsed =
            JsonNode.Parse """{"ignored": 1, "other": 2}"""
            |> IgnoredAndExtensionData.jsonParse

        parsed.Ignored |> shouldEqual None

        parsed.Rest
        |> Seq.map (fun (KeyValue (key, value)) -> key, value)
        |> Seq.toList
        |> shouldEqual [ "other", 2 ]

        (IgnoredAndExtensionData.toJsonNode
            { parsed with
                Ignored = Some 1
            })
            .ToJsonString ()
        |> shouldEqual """{"other":2}"""

    [<Test>]
    let ``Extension methods work on a type whose name needs backticks`` () =
        let value =
            {
                ``Some field`` = 3
            }

        let node = ``Type whose name needs backticks``.toJsonNode value
        node.ToJsonString () |> shouldEqual """{"some field":3}"""
        ``Type whose name needs backticks``.jsonParse node |> shouldEqual value
