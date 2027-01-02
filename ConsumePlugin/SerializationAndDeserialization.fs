namespace ConsumePlugin

open System
open System.Collections.Generic
open System.Text.Json.Serialization

[<WoofWare.Myriad.Plugins.JsonParse true>]
[<WoofWare.Myriad.Plugins.JsonSerialize true>]
type InnerTypeWithBoth =
    {
        [<JsonPropertyName("it's-a-me")>]
        Thing : Guid
        Map : Map<string, Uri>
        ReadOnlyDict : IReadOnlyDictionary<string, char list>
        Dict : IDictionary<Uri, bool>
        ConcreteDict : Dictionary<string, InnerTypeWithBoth>
    }

[<WoofWare.Myriad.Plugins.JsonParse true>]
[<WoofWare.Myriad.Plugins.JsonSerialize true>]
type SomeEnum =
    | Blah = 1
    | Thing = 0

[<WoofWare.Myriad.Plugins.JsonParse true>]
type EnumWithCapitals =
    | Metre = 0
    | metre = 1
    | Second = 2
    | METRE = 3

module AwkwardStrings =
    [<Literal>]
    let Start = "start"

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type AwkwardJsonNames =
    {
        [<JsonPropertyName "back\\table">]
        Regular : int
        [<JsonPropertyName @"verbatim ""quote"" \n">]
        Verbatim : int
        [<JsonPropertyName """triple "quote" \n""">]
        Triple : int
        [<JsonPropertyName "line\nbreak">]
        LineBreak : int
        [<JsonPropertyName(AwkwardStrings.Start + "\\new")>]
        Sum : int
        [<JsonPropertyName(AwkwardStrings.Start + ("\\typed" : string))>]
        Typed : int
        [<JsonPropertyName(if true then "\\branch" else "\\other")>]
        Conditional : int
        [<JsonPropertyName($"interpolated\\name {{{{braces}}}} 100%%")>]
        Interpolated : int
        ``field\name`` : int
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type AwkwardJsonCase = | [<JsonPropertyName "back\\table">] Case of ``some\name`` : int

[<WoofWare.Myriad.Plugins.JsonParse true>]
type AwkwardJsonEnum =
    | ``back\table`` = 1

module EnumNames =
    [<Literal>]
    let Constant = "a constant"

[<WoofWare.Myriad.Plugins.JsonParse true>]
type RenamedEnum =
    | [<JsonStringEnumMemberName "first-case">] First = 1
    | Second = 2
    | [<System.Text.Json.Serialization.JsonStringEnumMemberNameAttribute("back\\table")>] Third = 3
    | [<JsonStringEnumMemberName(EnumNames.Constant)>] Fourth = 4
    // These two differ only in case, and the attribute's name is the one that has to match exactly.
    | [<JsonStringEnumMemberName "sixth">] Fifth = 5
    | Sixth = 6
    // This differs only in capitals from a case which has no attribute.
    | SECOND = 7

[<Measure>]
type measure

[<WoofWare.Myriad.Plugins.JsonParse true>]
[<WoofWare.Myriad.Plugins.JsonSerialize true>]
type JsonRecordTypeWithBoth =
    {
        A : int
        B : string
        C : int list
        D : InnerTypeWithBoth
        E : string array
        Arr : int[]
        Byte : byte<measure>
        Sbyte : sbyte<measure>
        I : int<measure>
        I32 : int32<measure>
        I64 : int64<measure>
        U : uint<measure>
        U32 : uint32<measure>
        U64 : uint64<measure>
        F : float<measure>
        F32 : float32<measure>
        Single : single<measure>
        IntMeasureOption : int<measure> option
        IntMeasureNullable : int<measure> Nullable
        Enum : SomeEnum
        Timestamp : DateTimeOffset
        Unit : unit
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type FirstDu =
    | EmptyCase
    | Case1 of data : string
    | Case2 of record : JsonRecordTypeWithBoth * i : int

[<WoofWare.Myriad.Plugins.JsonParse true>]
[<WoofWare.Myriad.Plugins.JsonSerialize true>]
type HeaderAndValue =
    {
        Header : string
        Value : string
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type Foo =
    {
        Message : HeaderAndValue option
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type CollectionsOfNullable =
    {
        OptionList : int option list
        OptionArray : string option array
        NullableList : int Nullable list
        NullableArray : Nullable<int>[]
        OptionMap : Map<string, int option>
        NullableMap : Map<string, Nullable<int>>
        Records : HeaderAndValue option list
        Nested : int option list option list
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type UnionOfNullable = | NullableCase of option : int option * nullable : Nullable<int> * record : HeaderAndValue option

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
type CollectRemainingSystemNullable =
    {
        [<JsonExtensionData>]
        Others : Dictionary<string, Nullable<int>>
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type CollectRemaining =
    {
        Message : HeaderAndValue option
        [<JsonExtensionData>]
        Rest : Dictionary<string, System.Text.Json.Nodes.JsonNode>
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type OuterCollectRemaining =
    {
        [<JsonExtensionData>]
        Others : Dictionary<string, int>
        Remaining : CollectRemaining
    }

[<WoofWare.Myriad.Plugins.JsonSerialize>]
type CollectRemainingNullable =
    {
        [<JsonExtensionData>]
        Rest : Dictionary<string, int option>
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
type IgnoredWhenWriting =
    {
        [<JsonIgnore>]
        Ignored : string
        [<System.Text.Json.Serialization.JsonIgnoreAttribute(Condition = System.Text.Json.Serialization.JsonIgnoreCondition.Always)>]
        Always : int
        [<JsonIgnore(Condition = JsonIgnoreCondition.Never)>]
        Never : int option
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWriting)>]
        Writing : int
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenReading)>]
        Reading : int
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
        NullOption : int option
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
        NullNullable : Nullable<int>
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
        NullNode : System.Text.Json.Nodes.JsonNode
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
        NullList : int list
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
        NullString : string
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingDefault)>]
        DefaultOption : int option
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingDefault)>]
        DefaultNullable : Nullable<int>
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingDefault)>]
        DefaultNode : System.Text.Json.Nodes.JsonNode
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type EverythingIgnored =
    {
        [<JsonIgnore>]
        Secret : string option
        // We couldn't write this if we had to.
        [<JsonIgnore>]
        Callback : (int -> int) option
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type IgnoredWhenReading =
    {
        [<JsonIgnore>]
        Ignored : string option
        [<JsonIgnore>]
        IgnoredNullable : Nullable<int>
        [<JsonIgnore(Condition = JsonIgnoreCondition.Never)>]
        Never : int
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWriting)>]
        Writing : int
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingNull)>]
        Null : int option
        [<JsonIgnore(Condition = JsonIgnoreCondition.WhenWritingDefault)>]
        Default : int option
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type IgnoredAndExtensionData =
    {
        [<JsonIgnore>]
        Ignored : int option
        [<JsonExtensionData>]
        Rest : Dictionary<string, int>
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type ``Type whose name needs backticks`` =
    {
        ``Some field`` : int
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type ContainsADateTime =
    {
        Time : DateTime
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type WrittenAsStrings =
    {
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Int8 : int8
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Int16 : int16
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Int32 : int
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Int64 : int64
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        UInt8 : uint8
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        UInt16 : uint16
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        UInt32 : uint
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        UInt64 : uint64
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Float : float
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Float32 : float32
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Decimal : decimal
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Measured : float<measure>
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Nullable : Nullable<int>
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        List : float list
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Array : int array
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Map : Map<string, decimal>
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Dictionary : Dictionary<string, int>
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type OptionsWrittenAsStrings =
    {
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Option : int option
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Nested : Map<string, int option list> option
        // None of these is a number as far as System.Text.Json is concerned, so the attribute does nothing.
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        BigInt : bigint
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Flag : bool
        [<JsonNumberHandling(JsonNumberHandling.WriteAsString)>]
        Text : string
    }

module NumberHandlings =
    [<Literal>]
    let Strings =
        JsonNumberHandling.WriteAsString ||| JsonNumberHandling.AllowReadingFromString

    [<Literal>]
    let Numbers = JsonNumberHandling.AllowReadingFromString

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type CombinedRoundTrip =
    {
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString ||| JsonNumberHandling.WriteAsString)>]
        A : float
        [<JsonNumberHandling(NumberHandlings.Strings)>]
        B : int list
    }

/// Each of these fields uses the attribute of the record.
[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
[<JsonNumberHandling(JsonNumberHandling.WriteAsString ||| JsonNumberHandling.AllowReadingFromString)>]
type NumberHandlingOfRecord =
    {
        Number : int
        Float : float
        Measured : float<measure>
        Nullable : Nullable<int>
        List : int list
        Array : float32 array
        NullableList : Nullable<int64> list
        Map : Map<string, uint8>
        Dictionary : Dictionary<string, int>
    }

/// None of these fields uses the attribute of the record: they have their own attributes, or the wrong type.
[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
[<JsonNumberHandling(NumberHandlings.Strings)>]
type NumberHandlingOfFields =
    {
        [<JsonNumberHandling(JsonNumberHandling.Strict)>]
        Strict : int
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Reading : int
        Option : int option
        OptionList : int option list
        ListOption : int list option
        ListList : int list list
        ListMap : Map<string, int list>
        Record : HeaderAndValue
        Flag : bool
        Text : string
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
type NumberHandlingWhenWriting =
    {
        [<JsonNumberHandling(JsonNumberHandling.Strict)>]
        Strict : int
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Reading : int
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString
                             ||| JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        ReadingAndNamed : int
        [<JsonNumberHandling((JsonNumberHandling.AllowReadingFromString ||| JsonNumberHandling.WriteAsString)
                             ||| JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Combined : int
        [<JsonNumberHandling(NumberHandlings.Strings)>]
        ConstantStrings : int
        [<JsonNumberHandling(NumberHandlings.Numbers)>]
        ConstantNumbers : int
        [<JsonNumberHandling(NumberHandlings.Numbers ||| JsonNumberHandling.WriteAsString)>]
        ConstantAndName : int
        [<JsonNumberHandling(enum 2)>]
        Enum : int list
        [<JsonNumberHandling(handling = JsonNumberHandling.WriteAsString)>]
        Named : int
        [<JsonNumberHandling(handling = NumberHandlings.Strings)>]
        NamedConstant : int
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type MapsFromUri =
    {
        Map : Dictionary<Uri, int>
        // The code for this one serializes the inner maps before F# knows the type of their keys.
        Nested : Dictionary<Uri, IReadOnlyDictionary<Uri, int> list>
    }

[<WoofWare.Myriad.Plugins.JsonSerialize true>]
[<WoofWare.Myriad.Plugins.JsonParse true>]
type NestedCollections =
    {
        Offsets : DateTimeOffset list
        NullablesInLists : Nullable<int> list list
        NullablesInMaps : Map<string, Nullable<int> list>
        OptionalOffsets : DateTimeOffset list option
        NullableOffset : Nullable<DateTimeOffset>
        NullableOffsets : Nullable<DateTimeOffset> list
        NullableEnum : Nullable<SomeEnum>
        NullableBigInt : Nullable<bigint>
        Deep : Map<string, DateTimeOffset option list> array
    }
