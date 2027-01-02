namespace ConsumePlugin

open System.Collections.Generic
open System.Text.Json.Serialization

module Literals =
    [<Literal>]
    let something = "something"

[<WoofWare.Myriad.Plugins.JsonParse>]
type InnerType =
    {
        [<JsonPropertyName(Literals.something)>]
        Thing : string
    }

/// My whatnot
[<WoofWare.Myriad.Plugins.JsonParse>]
type JsonRecordType =
    {
        /// A thing!
        A : int
        /// Another thing!
        [<JsonPropertyName "another-thing">]
        B : string
        [<System.Text.Json.Serialization.JsonPropertyName "hi">]
        C : int list
        D : InnerType
        E : string array
        F : int[]
        G : IDictionary<string, System.Nullable<int>>
    }

[<WoofWare.Myriad.Plugins.JsonParse>]
type internal InternalTypeNotExtension =
    {
        [<JsonPropertyName(Literals.something)>]
        InternalThing : string
    }

[<WoofWare.Myriad.Plugins.JsonSerialize>]
type internal InternalTypeNotExtensionSerial =
    {
        [<JsonPropertyName(Literals.something)>]
        InternalThing2 : string
    }

[<WoofWare.Myriad.Plugins.JsonParse true>]
[<WoofWare.Myriad.Plugins.JsonSerialize true>]
type internal InternalTypeExtension =
    {
        [<JsonPropertyName(Literals.something)>]
        ExternalThing : string
    }

[<WoofWare.Myriad.Plugins.JsonParse true>]
type ToGetExtensionMethod =
    {
        Alpha : string
        Bravo : System.Uri
        Charlie : float
        Delta : float32
        Echo : single
        Foxtrot : double
        Golf : int64
        Hotel : uint64
        India : int
        Juliette : uint
        Kilo : int32
        Lima : uint32
        Mike : int16
        November : uint16
        Oscar : int8
        Papa : uint8
        Quebec : byte
        Tango : sbyte
        Uniform : decimal
        Victor : char
        Whiskey : bigint
    }

[<RequireQualifiedAccess>]
module ToGetExtensionMethod =
    let thisModuleWouldClash = 3

[<WoofWare.Myriad.Plugins.JsonParse true>]
[<WoofWare.Myriad.Plugins.JsonSerialize true>]
type ContainsABigInt =
    {
        BigNum : bigint
    }

[<WoofWare.Myriad.Plugins.JsonSerialize>]
type ContainsAJsonNode =
    {
        Payload : System.Text.Json.Nodes.JsonNode
    }

[<WoofWare.Myriad.Plugins.JsonParse true>]
type ContainsNumberHandling =
    {
        [<JsonNumberHandling(JsonNumberHandling.Strict)>]
        Strict : int
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Lenient : int
    }

module NumberHandling =
    [<Literal>]
    let Combined =
        JsonNumberHandling.WriteAsString ||| JsonNumberHandling.AllowReadingFromString

[<WoofWare.Myriad.Plugins.JsonParse true>]
type CombinedNumberHandling =
    {
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString ||| JsonNumberHandling.WriteAsString)>]
        Short : int
        [<JsonNumberHandling(System.Text.Json.Serialization.JsonNumberHandling.AllowReadingFromString
                             ||| System.Text.Json.Serialization.JsonNumberHandling.WriteAsString)>]
        Full : int
        [<JsonNumberHandling((JsonNumberHandling.WriteAsString ||| JsonNumberHandling.AllowReadingFromString)
                             ||| JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Three : float
        [<JsonNumberHandling(NumberHandling.Combined)>]
        Constant : int
        [<JsonNumberHandling(enum 1)>]
        Enum : int
        [<JsonNumberHandling(NumberHandling.Combined : System.Text.Json.Serialization.JsonNumberHandling)>]
        Typed : int
        [<JsonNumberHandling(JsonNumberHandling.Strict ||| JsonNumberHandling.WriteAsString)>]
        OnlyWrites : int
    }

[<Measure>]
type quoted

[<WoofWare.Myriad.Plugins.JsonParse true>]
type QuotedNumbers =
    {
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Int8 : int8
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Int16 : int16
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Int32 : int
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Int64 : int64
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        UInt8 : uint8
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        UInt16 : uint16
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        UInt32 : uint
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        UInt64 : uint64
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Float : float
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Float32 : float32
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Decimal : decimal
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Measured : float<quoted>
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Nullable : System.Nullable<int>
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        List : float list
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Map : Map<string, decimal>
    }

[<WoofWare.Myriad.Plugins.JsonParse true>]
type QuotedNamedNumbers =
    {
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Int8 : int8
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Int16 : int16
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Int32 : int
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Int64 : int64
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        UInt8 : uint8
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        UInt16 : uint16
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        UInt32 : uint
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        UInt64 : uint64
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Float : float
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Float32 : float32
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Decimal : decimal
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Measured : float<quoted>
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Nullable : System.Nullable<int>
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        List : float list
        [<JsonNumberHandling(JsonNumberHandling.AllowNamedFloatingPointLiterals)>]
        Map : Map<string, decimal>
    }

[<WoofWare.Myriad.Plugins.JsonParse true>]
type CultureSensitive =
    {
        Date : System.DateOnly
        Time : System.DateTime
        Offset : System.DateTimeOffset
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Float : float
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Decimal : decimal
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Negative : int
        [<JsonNumberHandling(JsonNumberHandling.AllowReadingFromString)>]
        Flag : bool
    }
