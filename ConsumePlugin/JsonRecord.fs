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
