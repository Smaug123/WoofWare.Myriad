namespace WoofWare.Myriad.Plugins

open Fantomas.FCS.Syntax
open Fantomas.FCS.SyntaxTrivia
open WoofWare.Whippet.Fantomas

type internal JsonParseOutputSpec =
    {
        ExtensionMethods : bool
    }

[<RequireQualifiedAccess>]
module internal JsonParseGenerator =
    open Fantomas.FCS.Text.Range

    /// What to do with a number which is in quotes.
    [<RequireQualifiedAccess>]
    type QuotedNumbers =
        | Refuse
        /// Accept only "NaN", "Infinity" and "-Infinity".
        | OnlyNamed
        /// Accept any number if this expression is true when the generated code runs.
        | AcceptIf of SynExpr

    type JsonParseOption =
        {
            QuotedNumbers : QuotedNumbers
        }

        static member None =
            {
                QuotedNumbers = QuotedNumbers.Refuse
            }

    /// (match {indexed} with | null -> raise (System.Collections.Generic.KeyNotFoundException ({propertyName} not found)) | v -> v)
    let assertPropertyExists (propertyName : SynExpr) (indexed : SynExpr) =
        let raiseExpr =
            SynExpr.applyFunction
                (SynExpr.createIdent "sprintf")
                (SynExpr.CreateConst "Required key '%s' not found on JSON object")
            |> SynExpr.applyTo (SynExpr.paren propertyName)
            |> SynExpr.paren
            |> SynExpr.applyFunction (
                SynExpr.createLongIdent [ "System" ; "Collections" ; "Generic" ; "KeyNotFoundException" ]
            )
            |> SynExpr.paren
            |> SynExpr.applyFunction (SynExpr.createIdent "raise")

        [
            SynMatchClause.create (SynPat.named "None") raiseExpr
            SynMatchClause.create (SynPat.nameWithArgs "Some" [ SynPat.named "v" ]) (SynExpr.createIdent "v")
        ]
        |> SynExpr.createMatch indexed
        |> SynExpr.paren

    /// {node}.AsValue().GetValue<{typeName}> ()
    /// If `propertyName` is Some, uses `assertPropertyExists {node}` instead of `{node}`.
    let asValueGetValue (propertyName : SynExpr option) (typeName : string) (node : SynExpr) : SynExpr =
        match propertyName with
        | None -> node
        | Some propertyName -> assertPropertyExists propertyName node
        |> SynExpr.callMethod "AsValue"
        |> SynExpr.callGenericMethod' "GetValue" typeName

    let asValueGetValueIdent (propertyName : SynExpr option) (typeName : LongIdent) (node : SynExpr) : SynExpr =
        match propertyName with
        | None -> node
        | Some propertyName -> assertPropertyExists propertyName node
        |> SynExpr.callMethod "AsValue"
        |> SynExpr.callGenericMethod (SynLongIdent.createS "GetValue") [ SynType.createLongIdent typeName ]

    /// {node}.AsObject()
    /// If `propertyName` is Some, uses `assertPropertyExists {node}` instead of `{node}`.
    let asObject (propertyName : SynExpr option) (node : SynExpr) : SynExpr =
        match propertyName with
        | None -> node
        | Some propertyName -> assertPropertyExists propertyName node
        |> SynExpr.callMethod "AsObject"

    /// {type}.jsonParse {node}
    let typeJsonParse (typeName : LongIdent) (node : SynExpr) : SynExpr =
        node
        |> SynExpr.applyFunction (SynExpr.createLongIdent' (typeName @ [ Ident.create "jsonParse" ]))

    /// collectionType is e.g. "List"; we'll be calling `ofSeq` on it.
    /// body is the body of a lambda which takes a parameter `elt`.
    /// {assertPropertyExists node}.AsArray()
    /// |> Seq.map (fun elt -> {assertNotNull} {body})
    /// |> {collectionType}.ofSeq
    /// If the element type is nullable, then `elt` may be null, and we leave it to `body` to handle that.
    let asArrayMapped
        (propertyName : SynExpr option)
        (elementType : SynType)
        (collectionType : string)
        (node : SynExpr)
        (body : SynExpr)
        : SynExpr
        =
        match propertyName with
        | None -> node
        | Some propertyName -> assertPropertyExists propertyName node
        |> SynExpr.callMethod "AsArray"
        |> SynExpr.pipeThroughFunction (
            match JsonNodeWithNullability.Identify elementType with
            | Nullable -> body
            | CannotBeNull ->
                body
                |> JsonSerializeGenerator.assertNotNull
                    (Ident.create "elt")
                    (match propertyName with
                     | None ->
                         SynExpr.CreateConst
                             $"Expected element of array (element type %s{SynType.toHumanReadableString elementType}) to be non-null, but found a null element"
                     | Some propertyName ->
                         SynExpr.CreateConst
                             $"Expected element of array (element type %s{SynType.toHumanReadableString elementType}) to be non-null, but found a null element, at %%s"
                         |> SynExpr.applyFunction (SynExpr.createIdent "sprintf")
                         |> SynExpr.applyTo propertyName)
            |> SynExpr.createLambda "elt"
            |> SynExpr.applyFunction (SynExpr.createLongIdent [ "Seq" ; "map" ])
        )
        |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ collectionType ; "ofSeq" ])

    let private invariantCulture : SynExpr =
        SynExpr.createLongIdent [ "System" ; "Globalization" ; "CultureInfo" ; "InvariantCulture" ]

    /// {typeName}.Parse ({text}, System.Globalization.CultureInfo.InvariantCulture)
    ///
    /// JSON looks the same in every culture. Without this, "1.5" means 15 in Germany.
    let private parseInvariant (typeName : LongIdent) (text : SynExpr) : SynExpr =
        let parse =
            List.append typeName [ Ident.create "Parse" ] |> SynExpr.createLongIdent'

        match List.last(typeName).idText with
        // A `bool` is the same in every culture, so `Boolean.Parse` can't be given one.
        | "Boolean" -> SynExpr.applyFunction parse (SynExpr.paren text)
        | _ -> SynExpr.tuple [ text ; invariantCulture ] |> SynExpr.applyFunction parse

    /// Read a number from a string as System.Text.Json does, and with the same parser. `Int32.Parse` and so on are more
    /// lenient: for example, they can allow spaces, and the commas in "1,000". The result is only valid in an exception
    /// handler, because it calls `reraise` if the string isn't a number.
    ///
    /// If `onlyNamed`, then the type must be a floating-point one, and we only accept "NaN", "Infinity" and "-Infinity".
    let private parseQuotedNumber (onlyNamed : bool) (typeName : LongIdent) (text : SynExpr) : SynExpr =
        let onType (name : string) : SynExpr =
            List.append typeName [ Ident.create name ] |> SynExpr.createLongIdent'

        // let bytes = System.Text.Encoding.UTF8.GetBytes ({text})
        // let mutable number = Unchecked.defaultof<{typeName}>
        // let mutable length = 0
        // if Utf8Parser.TryParse (ReadOnlySpan<System.Byte> bytes, &number, &length) && length = bytes.Length && {condition} then
        //     number
        // else
        //     reraise ()
        let parse (condition : SynExpr option) (text : SynExpr) : SynExpr =
            let letMutable (name : string) (value : SynExpr) (body : SynExpr) : SynExpr =
                SynExpr.createLet
                    [
                        SynBinding.basic [ Ident.create name ] [] value
                        |> SynBinding.withMutability true
                    ]
                    body

            let addressOf (name : string) : SynExpr =
                SynExpr.AddressOf (true, SynExpr.createIdent name, range0, range0)

            let isNumber =
                SynExpr.tuple
                    [
                        SynExpr.createIdent "bytes"
                        |> SynExpr.applyFunction (
                            SynExpr.createLongIdent [ "System" ; "ReadOnlySpan" ]
                            |> SynExpr.typeApp [ SynType.createLongIdent' [ "System" ; "Byte" ] ]
                        )
                        addressOf "number"
                        addressOf "length"
                    ]
                |> SynExpr.applyFunction (
                    SynExpr.createLongIdent [ "System" ; "Buffers" ; "Text" ; "Utf8Parser" ; "TryParse" ]
                )

            let isWholeString =
                SynExpr.equals (SynExpr.createIdent "length") (SynExpr.createLongIdent [ "bytes" ; "Length" ])

            let conditions =
                isNumber :: isWholeString :: Option.toList condition
                |> List.reduce SynExpr.booleanAnd

            SynExpr.createIdent "number"
            |> SynExpr.ifThenElse conditions SynExpr.reraise
            |> letMutable "length" (SynExpr.CreateConst 0)
            |> letMutable
                "number"
                (SynExpr.createLongIdent [ "Unchecked" ; "defaultof" ]
                 |> SynExpr.typeApp [ SynType.createLongIdent typeName ])
            |> SynExpr.createLet
                [
                    SynExpr.paren text
                    |> SynExpr.applyFunction (
                        SynExpr.createLongIdent [ "System" ; "Text" ; "Encoding" ; "UTF8" ; "GetBytes" ]
                    )
                    |> SynBinding.basic [ Ident.create "bytes" ] []
                ]

        match List.last(typeName).idText with
        | "Double"
        | "Single" ->
            let named (name : string) (value : string) : SynMatchClause =
                SynMatchClause.create
                    (SynPat.createConst (SynConst.String (name, SynStringKind.Regular, range0)))
                    (onType value)

            // The parser gives infinity if the number is too big.
            let isFinite =
                let isNot (test : string) : SynExpr =
                    SynExpr.createIdent "number"
                    |> SynExpr.paren
                    |> SynExpr.applyFunction (onType test)
                    |> SynExpr.paren
                    |> SynExpr.applyFunction (SynExpr.createIdent "not")

                SynExpr.booleanAnd (isNot "IsNaN") (isNot "IsInfinity")

            [
                named "NaN" "NaN"
                named "Infinity" "PositiveInfinity"
                named "-Infinity" "NegativeInfinity"
                if onlyNamed then
                    SynMatchClause.create (SynPat.named "_") SynExpr.reraise
                else
                    parse (Some isFinite) (SynExpr.createIdent "text")
                    |> SynMatchClause.create (SynPat.named "text")
            ]
            |> SynExpr.createMatch text
        // System.Text.Json doesn't allow the attribute on a `bool`, but we do.
        | "Boolean" -> parseInvariant typeName text
        | _ -> parse None text

    /// fun kvp -> let key = {key(kvp)} in let value = {value(kvp)} in (key, value))
    /// The inputs will be fed with appropriate SynExprs to apply them to the `kvp.Key` and `kvp.Value` args.
    let dictionaryMapper
        (propertyName : SynExpr option)
        (valueTypeIsNullable : bool)
        (key : SynExpr -> SynExpr)
        (valueType : SynType)
        (value : SynExpr -> SynExpr)
        : SynExpr
        =
        let keyArg = SynExpr.createLongIdent [ "kvp" ; "Key" ] |> SynExpr.paren

        let valueArg =
            let value = SynExpr.createLongIdent [ "kvp" ; "Value" ]

            if valueTypeIsNullable then
                value
                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "ofObj" ])
            else
                value

        let value =
            if valueTypeIsNullable then
                (value (SynExpr.createIdent "value"))
            else
                let errorMessage =
                    match propertyName with
                    | None ->
                        SynExpr.CreateConst
                            $"Expected dictionary value of type %s{SynType.toHumanReadableString valueType} to be non-null, but it was null"
                    | Some propertyName ->
                        SynExpr.CreateConst
                            $"Expected dictionary value of type %s{SynType.toHumanReadableString valueType} to be non-null, but it was null, at key %%s"
                        |> SynExpr.applyFunction (SynExpr.createIdent "sprintf")
                        |> SynExpr.applyTo propertyName

                JsonSerializeGenerator.assertNotNull
                    (Ident.create "value")
                    errorMessage
                    (value (SynExpr.createIdent "value"))

        // No need to paren here, we're on the LHS of a `let`
        SynExpr.tupleNoParen [ SynExpr.createIdent "key" ; value ]
        |> SynExpr.createLet [ SynBinding.basic [ Ident.create "value" ] [] valueArg ]
        |> SynExpr.createLet [ SynBinding.basic [ Ident.create "key" ] [] (key keyArg) ]
        |> SynExpr.createLambda "kvp"

    /// A conforming JSON object has only strings as keys. But it would be reasonable to allow the user
    /// to parse these as URIs, for example.
    let parseKeyString (desiredType : SynType) (key : SynExpr) : SynExpr =
        match desiredType with
        | String -> key
        | Uri ->
            key
            |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "System" ; "Uri" ])
        | _ ->
            failwithf
                $"Unable to parse the key type %+A{desiredType} of a JSON object. Keys are strings, and this plugin does not know how to convert to that from a string."

    let private parseNumberType
        (options : JsonParseOption)
        (propertyName : SynExpr option)
        (node : SynExpr)
        (typeName : LongIdent)
        =
        let basic = asValueGetValueIdent propertyName typeName node

        let isFloatingPoint =
            match List.last(typeName).idText with
            | "Double"
            | "Single" -> true
            | _ -> false

        let parseQuoted =
            let text = asValueGetValue propertyName "string" node

            match options.QuotedNumbers with
            | QuotedNumbers.Refuse -> None
            | QuotedNumbers.OnlyNamed ->
                if isFloatingPoint then
                    parseQuotedNumber true typeName text |> Some
                else
                    None
            | QuotedNumbers.AcceptIf condition ->
                parseQuotedNumber false typeName text
                |> SynExpr.ifThenElse condition SynExpr.reraise
                |> Some

        match parseQuoted with
        | None -> basic
        | Some parseQuoted ->
            let cond =
                SynExpr.DotGet (SynExpr.createIdent "exc", range0, SynLongIdent.createS "Message", range0)
                |> SynExpr.callMethodArg "Contains" (SynExpr.CreateConst "cannot be converted to")

            let handler = parseQuoted |> SynExpr.ifThenElse cond SynExpr.reraise

            basic
            |> SynExpr.pipeThroughTryWith
                (SynPat.IsInst (
                    SynType.LongIdent (SynLongIdent.createS' [ "System" ; "InvalidOperationException" ]),
                    range0
                ))
                handler

    let rec parseNullableNode
        // TODO: unused?!
        (propertyName : SynExpr option)
        (options : JsonParseOption)
        (fieldType : SynType)
        (node : SynExpr)
        : SynExpr
        =
        match fieldType with
        | OptionType ty ->
            match ty with
            | OptionType _
            | NullableType _ ->
                failwith
                    $"Nested nullable types are not supported, because we can't distinguish between None and Some None. %s{SynType.toHumanReadableString ty}"
            | _ ->

            let someClause =
                parseNonNullableNode None options ty (SynExpr.createIdent "v")
                |> SynExpr.pipeThroughFunction (SynExpr.createIdent "Some")
                |> SynMatchClause.create (SynPat.nameWithArgs "Some" [ SynPat.named "v" ])

            [
                SynMatchClause.create (SynPat.named "None") (SynExpr.createIdent "None")
                someClause
            ]
            |> SynExpr.createMatch node
        | NullableType ty ->
            match ty with
            | OptionType _
            | NullableType _ ->
                failwith
                    $"Nested nullable types are not supported, because we can't distinguish between None and Some None. %s{SynType.toHumanReadableString ty}"
            | _ ->

            let someClause =
                parseNonNullableNode None options ty (SynExpr.createIdent "v")
                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "System" ; "Nullable" ])
                |> SynMatchClause.create (SynPat.nameWithArgs "Some" [ SynPat.named "v" ])

            [
                SynMatchClause.create
                    (SynPat.named "None")
                    (SynExpr.applyFunction (SynExpr.createLongIdent [ "System" ; "Nullable" ]) (SynExpr.CreateConst ()))
                someClause
            ]
            |> SynExpr.createMatch node
        | _ ->
            failwith
                $"Encountered type %s{SynType.toHumanReadableString fieldType} which is expected to be nullable, but couldn't identify it"

    /// Given `node.["town"]`, for example, choose how to obtain a JSON value from it.
    /// The property name is used in error messages at runtime to show where a JSON
    /// parse error occurred; supply `None` to indicate "don't validate".
    and parseNonNullableNode
        (propertyName : SynExpr option)
        (options : JsonParseOption)
        (fieldType : SynType)
        (node : SynExpr)
        : SynExpr
        =
        // TODO: parsing format for DateTime etc
        match fieldType with
        | OptionType _
        | NullableType _ ->
            failwith
                $"Unexpectedly parsing nullable type %s{SynType.toHumanReadableString fieldType} as if it were non-nullable."
        // Struct types
        | DateOnly ->
            node
            |> asValueGetValue propertyName "string"
            |> parseInvariant [ Ident.create "System" ; Ident.create "DateOnly" ]
        | DateTime ->
            node
            |> asValueGetValue propertyName "string"
            |> fun text ->
                // Without the style, a time in UTC is converted to the machine's time zone.
                SynExpr.tuple
                    [
                        text
                        invariantCulture
                        SynExpr.createLongIdent [ "System" ; "Globalization" ; "DateTimeStyles" ; "RoundtripKind" ]
                    ]
            |> SynExpr.applyFunction (SynExpr.createLongIdent [ "System" ; "DateTime" ; "Parse" ])
        | NumberType typeName -> parseNumberType options propertyName node typeName
        | Guid ->
            node
            |> asValueGetValue propertyName "string"
            |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "System" ; "Guid" ; "Parse" ])
        // Reference types
        | Uri ->
            node
            |> asValueGetValue propertyName "string"
            |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "System" ; "Uri" ])
        | DateTimeOffset ->
            node
            |> asValueGetValue propertyName "string"
            |> parseInvariant [ Ident.create "System" ; Ident.create "DateTimeOffset" ]
        | PrimitiveType typeName -> asValueGetValueIdent propertyName typeName node
        | ListType ty ->
            match JsonNodeWithNullability.Identify ty with
            | CannotBeNull ->
                parseNonNullableNode None options ty (SynExpr.createIdent "elt")
                |> asArrayMapped propertyName ty "List" node
            | Nullable ->
                SynExpr.createIdent "elt"
                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "ofObj" ])
                |> parseNullableNode None options ty
                |> asArrayMapped propertyName ty "List" node
        | ArrayType ty ->
            match JsonNodeWithNullability.Identify ty with
            | CannotBeNull ->
                parseNonNullableNode None options ty (SynExpr.createIdent "elt")
                |> asArrayMapped propertyName ty "Array" node
            | Nullable ->
                SynExpr.createIdent "elt"
                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "ofObj" ])
                |> parseNullableNode None options ty
                |> asArrayMapped propertyName ty "Array" node
        | IDictionaryType (keyType, valueType) ->
            match JsonNodeWithNullability.Identify valueType with
            | CannotBeNull ->
                node
                |> asObject propertyName
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (dictionaryMapper
                            propertyName
                            false
                            (parseKeyString keyType)
                            valueType
                            (parseNonNullableNode None options valueType))
                )
                |> SynExpr.pipeThroughFunction (SynExpr.createIdent "dict")
            | Nullable ->
                node
                |> asObject propertyName
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (dictionaryMapper
                            propertyName
                            true
                            (parseKeyString keyType)
                            valueType
                            (parseNullableNode None options valueType))
                )
                |> SynExpr.pipeThroughFunction (SynExpr.createIdent "dict")
        | DictionaryType (keyType, valueType) ->
            match JsonNodeWithNullability.Identify valueType with
            | CannotBeNull ->
                node
                |> asObject propertyName
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (dictionaryMapper
                            propertyName
                            false
                            (parseKeyString keyType)
                            valueType
                            (parseNonNullableNode None options valueType))
                )
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (SynExpr.createLongIdent [ "System" ; "Collections" ; "Generic" ; "KeyValuePair" ])
                )
                |> SynExpr.pipeThroughFunction (
                    SynExpr.createLongIdent [ "System" ; "Collections" ; "Generic" ; "Dictionary" ]
                )
            | Nullable ->
                node
                |> asObject propertyName
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (dictionaryMapper
                            propertyName
                            true
                            (parseKeyString keyType)
                            valueType
                            (parseNullableNode None options valueType))
                )
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (SynExpr.createLongIdent [ "System" ; "Collections" ; "Generic" ; "KeyValuePair" ])
                )
                |> SynExpr.pipeThroughFunction (
                    SynExpr.createLongIdent [ "System" ; "Collections" ; "Generic" ; "Dictionary" ]
                )
        | IReadOnlyDictionaryType (keyType, valueType) ->
            match JsonNodeWithNullability.Identify valueType with
            | CannotBeNull ->
                node
                |> asObject propertyName
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (dictionaryMapper
                            propertyName
                            false
                            (parseKeyString keyType)
                            valueType
                            (parseNonNullableNode None options valueType))
                )
                |> SynExpr.pipeThroughFunction (SynExpr.createIdent "readOnlyDict")
            | Nullable ->
                node
                |> asObject propertyName
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (dictionaryMapper
                            propertyName
                            true
                            (parseKeyString keyType)
                            valueType
                            (parseNullableNode None options valueType))
                )
                |> SynExpr.pipeThroughFunction (SynExpr.createIdent "readOnlyDict")
        | MapType (keyType, valueType) ->
            match JsonNodeWithNullability.Identify valueType with
            | CannotBeNull ->
                node
                |> asObject propertyName
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (dictionaryMapper
                            propertyName
                            false
                            (parseKeyString keyType)
                            valueType
                            (parseNonNullableNode None options valueType))
                )
                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Map" ; "ofSeq" ])
            | Nullable ->
                node
                |> asObject propertyName
                |> SynExpr.pipeThroughFunction (
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "Seq" ; "map" ])
                        (dictionaryMapper
                            propertyName
                            true
                            (parseKeyString keyType)
                            valueType
                            (parseNullableNode None options valueType))
                )
                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Map" ; "ofSeq" ])
        | BigInt ->
            SynExpr.createLongIdent [ "System" ; "Numerics" ; "BigInteger" ; "Parse" ]
            |> SynExpr.applyTo (
                SynExpr.tuple
                    [
                        node |> SynExpr.callMethod "ToJsonString"
                        SynExpr.createLongIdent [ "System" ; "Globalization" ; "NumberStyles" ; "Float" ]
                        invariantCulture
                    ]
            )

        | Measure (_measure, primType) ->
            parseNumberType options propertyName node primType
            |> SynExpr.pipeThroughFunction (Measure.getLanguagePrimitivesMeasure primType)
        | JsonNode -> node
        | UnitType -> SynExpr.CreateConst ()
        | fieldType ->
            // Let's just hope that we've also got our own type annotation!
            let typeName =
                match fieldType with
                | SynType.LongIdent ident -> ident.LongIdent
                | _ -> failwith $"Unrecognised type: %+A{fieldType}"

            match propertyName with
            | None -> node
            | Some propertyName -> assertPropertyExists propertyName node
            |> typeJsonParse typeName

    /// propertyName is probably a string literal, but it could be a [<Literal>] variable
    /// The result of this function is the body of a let-binding (not including the LHS of that let-binding).
    let createParseRhs (options : JsonParseOption) (propertyName : SynExpr) (fieldType : SynType) : SynExpr =
        match JsonNodeWithNullability.Identify fieldType with
        | Nullable ->
            let objectToParse =
                SynExpr.createIdent "node"
                |> SynExpr.index propertyName
                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "ofObj" ])

            parseNullableNode (Some propertyName) options fieldType objectToParse
        | CannotBeNull ->
            [
                SynMatchClause.create
                    (SynPat.named "None")
                    (SynExpr.applyFunction
                        (SynExpr.createIdent "raise")
                        (SynExpr.paren (
                            SynExpr.applyFunction
                                (SynExpr.createLongIdent
                                    [ "System" ; "Collections" ; "Generic" ; "KeyNotFoundException" ])
                                (SynExpr.applyFunction
                                    (SynExpr.createIdent "sprintf")
                                    (SynExpr.CreateConst "Required key '%s' not found on JSON object")
                                 |> SynExpr.applyTo (SynExpr.paren propertyName)
                                 |> SynExpr.paren)
                        )))
                SynMatchClause.create
                    (SynPat.nameWithArgs "Some" [ SynPat.named "node" ])
                    (parseNonNullableNode None options fieldType (SynExpr.createIdent "node"))
            ]
            |> SynExpr.createMatch (
                SynExpr.createIdent "node"
                |> SynExpr.index propertyName
                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "ofObj" ])
            )

    let isJsonNumberHandling (literal : LongIdent) : bool =
        match List.rev literal |> List.map (fun ident -> ident.idText) with
        | [ _ ; "JsonNumberHandling" ]
        | [ _ ; "JsonNumberHandling" ; "Serialization" ]
        | [ _ ; "JsonNumberHandling" ; "Serialization" ; "Json" ]
        | [ _ ; "JsonNumberHandling" ; "Serialization" ; "Json" ; "Text" ]
        | [ _ ; "JsonNumberHandling" ; "Serialization" ; "Json" ; "Text" ; "System" ] -> true
        | _ -> false

    /// `populateNode` will be inserted before we return the `node` variable.
    ///
    /// That is, we give you access to a `JsonNode` called `node`,
    /// and you must return a `typeName`.
    let scaffolding (spec : JsonParseOutputSpec) (typeName : LongIdent) (functionBody : SynExpr) : SynModuleDecl =
        let xmlDoc = PreXmlDoc.create "Parse from a JSON node."

        let returnInfo = SynType.createLongIdent typeName

        let inputArg = "node"
        let functionName = Ident.create "jsonParse"

        let arg =
            SynPat.named inputArg
            |> SynPat.annotateType (SynType.createLongIdent' [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonNode" ])

        if spec.ExtensionMethods then
            let binding =
                SynBinding.basic [ functionName ] [ arg ] functionBody
                |> SynBinding.withXmlDoc xmlDoc
                |> SynBinding.withReturnAnnotation returnInfo
                |> SynMemberDefn.staticMember

            let componentInfo =
                SynComponentInfo.createLong typeName
                |> SynComponentInfo.withDocString (PreXmlDoc.create "Extension methods for JSON parsing")

            let containingType =
                SynTypeDefnRepr.augmentation ()
                |> SynTypeDefn.create componentInfo
                |> SynTypeDefn.withMemberDefns [ binding ]

            SynModuleDecl.Types ([ containingType ], range0)
        else
            SynBinding.basic [ functionName ] [ arg ] functionBody
            |> SynBinding.withXmlDoc xmlDoc
            |> SynBinding.withReturnAnnotation returnInfo
            |> SynModuleDecl.createLet

    /// System.Text.Json.Serialization.JsonNumberHandling.{name}
    let private jsonNumberHandling (name : string) : SynExpr =
        SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Serialization" ; "JsonNumberHandling" ; name ]

    /// The generated file doesn't have the user's `open`s, so write out in full each name in an expression such as
    /// `JsonNumberHandling.AllowReadingFromString ||| JsonNumberHandling.WriteAsString`.
    let rec private qualifyJsonNumberHandling (expr : SynExpr) : SynExpr =
        match expr with
        | SynExpr.LongIdent (_, SynLongIdent (ident, _, _), _, _) when isJsonNumberHandling ident ->
            jsonNumberHandling (List.last ident).idText
        | SynExpr.Paren (inner, left, right, range) ->
            SynExpr.Paren (qualifyJsonNumberHandling inner, left, right, range)
        | SynExpr.App (flag, isInfix, func, arg, range) ->
            SynExpr.App (flag, isInfix, qualifyJsonNumberHandling func, qualifyJsonNumberHandling arg, range)
        | expr -> expr

    let getParseOptions (fieldAttrs : SynAttribute list) =
        (JsonParseOption.None, fieldAttrs)
        ||> List.fold (fun options attr ->
            if AstHelper.isAttributeNamed "JsonNumberHandling" attr then
                let allowReadingFromString = jsonNumberHandling "AllowReadingFromString"

                let quotedNumbers =
                    match JsonSerializeGenerator.getNumberHandlingArg attr with
                    | SynExpr.LongIdent (_, SynLongIdent (ident, _, _), _, _) when isJsonNumberHandling ident ->
                        match (List.last ident).idText with
                        // This is how we read numbers when there is no attribute.
                        | "Strict" -> QuotedNumbers.Refuse
                        | "AllowNamedFloatingPointLiterals" -> QuotedNumbers.OnlyNamed
                        | _ ->

                        // We treat every other name as `AllowReadingFromString`. That is more lenient than
                        // System.Text.Json, which reads no strings for `WriteAsString`.
                        SynExpr.equals allowReadingFromString allowReadingFromString
                        |> QuotedNumbers.AcceptIf
                    | arg ->
                        // This is a combination of flags, or a constant, which might also be one. The annotation is for
                        // an expression such as `enum 1`, whose type F# wouldn't otherwise know.
                        qualifyJsonNumberHandling arg
                        |> SynExpr.paren
                        |> SynExpr.typeAnnotate (
                            SynType.createLongIdent'
                                [ "System" ; "Text" ; "Json" ; "Serialization" ; "JsonNumberHandling" ]
                        )
                        |> SynExpr.paren
                        |> SynExpr.callMethodArg "HasFlag" (SynExpr.paren allowReadingFromString)
                        |> QuotedNumbers.AcceptIf

                {
                    QuotedNumbers = quotedNumbers
                }
            else
                options
        )

    /// The value to give to this field without reading it, if its `[<JsonIgnore>]` attribute says not to read it.
    let private valueIfIgnored (typeName : LongIdent) (field : SynFieldData<Ident>) : SynExpr option =
        match JsonSerializeGenerator.getIgnoreCondition typeName field, field.Type with
        | JsonIgnoreCondition.Never, _
        | JsonIgnoreCondition.WhenWritingDefault, _
        | JsonIgnoreCondition.WhenWritingNull, _
        | JsonIgnoreCondition.WhenWriting, _ -> None
        | JsonIgnoreCondition.Always, OptionType _ -> SynExpr.createIdent "None" |> Some
        | JsonIgnoreCondition.Always, NullableType _ ->
            SynExpr.createLongIdent [ "System" ; "Nullable" ]
            |> SynExpr.applyTo (SynExpr.CreateConst ())
            |> Some
        | JsonIgnoreCondition.Always, _ ->
            JsonSerializeGenerator.refuseJsonIgnore
                typeName
                field
                "leaves the JSON parser with no value to give to that field. Make the field an option, and it will be None; or remove the attribute, and the parser will read the field."
        | JsonIgnoreCondition.WhenReading, _ ->
            JsonSerializeGenerator.refuseJsonIgnore
                typeName
                field
                "has the condition WhenReading, which the JSON parser doesn't support."

    /// Whether this is `typeof<JsonStringEnumConverter>` or `typeof<JsonStringEnumConverter<MyEnum>>`.
    let private isJsonStringEnumConverter (arg : SynExpr) : bool =
        match SynExpr.stripOptionalParen arg with
        | SynExpr.TypeApp (SynExpr.Ident typeOf, _, [ ty ], _, _, _, _) when typeOf.idText = "typeof" ->
            match ty with
            | SynType.LongIdent name
            | SynType.App (typeName = SynType.LongIdent name) ->
                (List.last name.LongIdent).idText = "JsonStringEnumConverter"
            | _ -> false
        | _ -> false

    let createRecordMaker (spec : JsonParseOutputSpec) (typeName : LongIdent) (fields : SynFieldData<Ident> list) =
        JsonSerializeGenerator.refuseTwoExtensionFields typeName fields

        let propertyFields =
            fields
            |> List.map (fun fieldData ->
                // That converter reads the names of an enum's cases, and our parser for an enum always does.
                JsonSerializeGenerator.refuseJsonConverter isJsonStringEnumConverter typeName fieldData

                let extensionDataAttr =
                    fieldData.Attrs |> List.tryFind (AstHelper.isAttributeNamed "JsonExtensionData")

                let propertyName =
                    JsonSerializeGenerator.getPropertyName fieldData.Ident fieldData.Attrs

                propertyName, extensionDataAttr
            )

        let namedPropertyFields =
            propertyFields
            |> List.choose (fun (name, extension) ->
                match extension with
                | Some _ -> None
                | None -> Some name
            )

        JsonSerializeGenerator.refuseFieldsWithSameName typeName fields

        let isNamedPropertyField =
            match namedPropertyFields with
            | [] -> SynExpr.CreateConst false
            | _ ->
                namedPropertyFields
                |> List.map (fun fieldName -> SynExpr.equals (SynExpr.createIdent "key") fieldName)
                |> List.reduce SynExpr.booleanOr

        let valuesIfIgnored = fields |> List.map (valueIfIgnored typeName)

        let assignments =
            List.zip3 fields propertyFields valuesIfIgnored
            |> List.mapi (fun i (fieldData, (propertyName, extensionDataAttr), valueIfIgnored) ->
                match valueIfIgnored with
                | Some _ -> None
                | None ->

                let options = getParseOptions fieldData.Attrs

                let accIdent = Ident.create $"arg_%i{i}"

                match extensionDataAttr with
                | Some _ ->
                    // Can't go through the usual parse logic here, because that will try and identify the node that's
                    // been labelled. The whole point of JsonExtensionData is that there is no such node!
                    let valType =
                        match fieldData.Type with
                        | DictionaryType (String, v) -> v
                        | _ -> failwith "Expected JsonExtensionData to be Dictionary<string, _>"

                    SynExpr.ifThenElse
                        isNamedPropertyField
                        (SynExpr.callMethodArg
                            "Add"
                            (SynExpr.tuple
                                [
                                    SynExpr.createIdent "key"
                                    createParseRhs options (SynExpr.createIdent "key") valType
                                ])
                            (SynExpr.createIdent "result"))
                        (SynExpr.CreateConst ())
                    |> SynExpr.createForEach
                        (SynPat.nameWithArgs "KeyValue" [ SynPat.named "key" ; SynPat.named "value" ])
                        (SynExpr.createIdent "node")
                    |> fun forEach -> [ forEach ; SynExpr.createIdent "result" ]
                    |> SynExpr.sequential
                    |> SynExpr.createLet
                        [
                            SynBinding.basic
                                [ Ident.create "result" ]
                                []
                                (SynExpr.typeApp
                                    [ SynType.string ; valType ]
                                    (SynExpr.createLongIdent [ "System" ; "Collections" ; "Generic" ; "Dictionary" ])
                                 |> SynExpr.applyTo (SynExpr.CreateConst ()))

                            SynBinding.basic
                                [ Ident.create "node" ]
                                []
                                (SynExpr.createIdent "node" |> SynExpr.callMethod "AsObject")
                        ]
                    |> SynBinding.basic [ accIdent ] []
                    |> Some
                | None ->

                createParseRhs options propertyName fieldData.Type
                |> SynBinding.basic [ accIdent ] []
                |> Some
            )
            |> List.choose id

        let finalConstruction =
            List.zip fields valuesIfIgnored
            |> List.mapi (fun i (fieldData, valueIfIgnored) ->
                SynLongIdent.createI fieldData.Ident,
                valueIfIgnored |> Option.defaultValue (SynExpr.createIdent $"arg_%i{i}")
            )
            |> SynExpr.createRecord None

        match assignments with
        | [] ->
            // We don't read any field, so check explicitly that this is an object.
            [
                SynExpr.createIdent "node"
                |> SynExpr.callMethod "AsObject"
                |> SynExpr.pipeThroughFunction (SynExpr.createIdent "ignore")
                finalConstruction
            ]
            |> SynExpr.sequential
        | _ ->

        (finalConstruction, assignments)
        ||> List.fold (fun final assignment -> SynExpr.createLet [ assignment ] final)

    let createUnionMaker (spec : JsonParseOutputSpec) (typeName : LongIdent) (fields : UnionCase<Ident> list) =
        JsonSerializeGenerator.refuseCasesWithSameName typeName fields

        fields
        |> List.map (fun case ->
            let propertyName = JsonSerializeGenerator.getPropertyName case.Name case.Attributes

            let body =
                if case.Fields.IsEmpty then
                    SynExpr.createLongIdent' (typeName @ [ case.Name ])
                else
                    case.Fields
                    |> List.map (fun field ->
                        let propertyName = JsonSerializeGenerator.getPropertyName field.Ident field.Attrs
                        let options = getParseOptions field.Attrs
                        createParseRhs options propertyName field.Type
                    )
                    |> SynExpr.tuple
                    |> SynExpr.applyFunction (SynExpr.createLongIdent' (typeName @ [ case.Name ]))
                    |> SynExpr.createLet
                        [
                            SynExpr.index (SynExpr.CreateConst "data") (SynExpr.createIdent "node")
                            |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "ofObj" ])
                            |> assertPropertyExists (SynExpr.CreateConst "data")
                            |> SynBinding.basic [ Ident.create "node" ] []
                        ]

            match propertyName with
            | SynExpr.Const (synConst, _) ->
                SynMatchClause.SynMatchClause (
                    SynPat.createConst synConst,
                    None,
                    body,
                    range0,
                    DebugPointAtTarget.Yes,
                    {
                        ArrowRange = Some range0
                        BarRange = Some range0
                    }
                )
            | _ ->
                SynMatchClause.create (SynPat.named "x") body
                |> SynMatchClause.withWhere (SynExpr.equals (SynExpr.createIdent "x") propertyName)
        )
        |> fun l ->
            l
            @ [
                let fail =
                    SynExpr.plus (SynExpr.CreateConst "Unrecognised 'type' field value: ") (SynExpr.createIdent "v")
                    |> SynExpr.paren
                    |> SynExpr.applyFunction (SynExpr.createIdent "failwith")

                SynMatchClause.SynMatchClause (
                    SynPat.named "v",
                    None,
                    fail,
                    range0,
                    DebugPointAtTarget.Yes,
                    {
                        ArrowRange = Some range0
                        BarRange = Some range0
                    }
                )
            ]
        |> SynExpr.createMatch (SynExpr.createIdent "ty")
        |> SynExpr.createLet
            [
                let property = SynExpr.CreateConst "type"

                SynExpr.createIdent "node"
                |> SynExpr.index property
                |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "ofObj" ])
                |> assertPropertyExists property
                |> SynExpr.pipeThroughFunction (
                    SynExpr.createLambda "v" (SynExpr.callGenericMethod' "GetValue" "string" (SynExpr.createIdent "v"))
                )
                |> SynBinding.basic [ Ident.create "ty" ] []
            ]

    /// The name which this enum case has in JSON, if `[<JsonStringEnumMemberName>]` gives it one.
    let private getEnumMemberName (attrs : SynAttribute list) : SynExpr option =
        attrs
        |> List.tryFind (AstHelper.isAttributeNamed "JsonStringEnumMemberName")
        |> Option.map (fun attr -> StringConstant.escapeWithin attr.ArgExpr |> SynExpr.stripOptionalParen)

    let createEnumMaker
        (spec : JsonParseOutputSpec)
        (typeName : LongIdent)
        (fields : (Ident * SynAttribute list) list)
        : SynExpr
        =
        let fields =
            fields |> List.map (fun (ident, attrs) -> ident, getEnumMemberName attrs)

        // The cases which `[<JsonStringEnumMemberName>]` renames. We don't know the value of a name which is a constant.
        let renamed =
            fields
            |> List.choose (fun (ident, name) -> name |> Option.map (fun name -> ident, name))

        fields
        |> List.choose (fun (ident, name) ->
            match name with
            | None -> Some (StringConstant.escape ident.idText, ident.idText)
            | Some (SynExpr.Const (SynConst.String (text = name), _)) -> Some (name, ident.idText)
            | Some _ -> None
        )
        |> List.groupBy fst
        |> List.iter (fun (name, cases) ->
            match cases with
            | (_, first) :: (_, second) :: _ ->
                let typeName = typeName |> List.map _.idText |> String.concat "."

                failwith
                    $"The cases '%s{first}' and '%s{second}' of the enum '%s{typeName}' have the same name in JSON, \"%s{name}\". Use [<JsonStringEnumMemberName>] to give them different names."
            | _ -> ()
        )

        let numberKind =
            [ "System" ; "Text" ; "Json" ; "JsonValueKind" ; "Number" ]
            |> List.map Ident.create

        let stringKind =
            [ "System" ; "Text" ; "Json" ; "JsonValueKind" ; "String" ]
            |> List.map Ident.create

        let fail =
            SynExpr.plus
                (SynExpr.CreateConst "Unrecognised kind for enum of type: ")
                (SynExpr.CreateConst (typeName |> List.map _.idText |> String.concat "."))
            |> SynExpr.paren
            |> SynExpr.applyFunction (SynExpr.createIdent "failwith")

        let failString =
            SynExpr.plus (SynExpr.CreateConst "Unrecognised value for enum: ") (SynExpr.createIdent "v")
            |> SynExpr.paren
            |> SynExpr.applyFunction (SynExpr.createIdent "failwith")

        /// The cases whose names differ only in capitals from another case's.
        let ambiguous =
            fields
            |> List.filter (fun (_, name) -> name.IsNone)
            |> List.map fst
            |> List.groupBy _.idText.ToLowerInvariant()
            |> List.collect (fun (_, cases) -> if cases.Length > 1 then cases else [])

        let parseString =
            fields
            |> List.filter (fun (_, name) -> name.IsNone)
            // If nothing matches exactly, then the first of an ambiguous group wins.
            |> List.distinctBy (fun (ident, _) -> ident.idText.ToLowerInvariant ())
            |> List.map (fun (ident, _) ->
                SynMatchClause.create
                    (SynPat.createConst (
                        SynConst.String (
                            StringConstant.escape (ident.idText.ToLowerInvariant ()),
                            SynStringKind.Regular,
                            range0
                        )
                    ))
                    (SynExpr.createLongIdent' (typeName @ [ ident ]))
            )
            |> fun l -> l @ [ SynMatchClause.create (SynPat.named "v") failString ]
            |> SynExpr.createMatch (
                match renamed, ambiguous with
                | [], [] -> asValueGetValue None "string" (SynExpr.createIdent "node")
                | _ -> SynExpr.createIdent "v"
                |> SynExpr.callMethod "ToLowerInvariant"
            )

        // Like System.Text.Json, ignore case in the name of a case, but not in a name from the attribute.
        let parseString =
            match renamed, ambiguous with
            | [], [] -> parseString
            | _ ->
                let ambiguous =
                    ambiguous |> List.map (fun ident -> ident, StringConstant.create ident.idText)

                renamed @ ambiguous
                |> List.map (fun (ident, name) ->
                    let body = SynExpr.createLongIdent' (typeName @ [ ident ])

                    match name with
                    | SynExpr.Const (name, _) -> SynMatchClause.create (SynPat.createConst name) body
                    | name ->
                        SynMatchClause.create (SynPat.named "x") body
                        |> SynMatchClause.withWhere (SynExpr.equals (SynExpr.createIdent "x") (SynExpr.paren name))
                )
                |> fun l -> l @ [ SynMatchClause.create (SynPat.named "v") parseString ]
                |> SynExpr.createMatch (asValueGetValue None "string" (SynExpr.createIdent "node"))

        [
            SynMatchClause.create
                (SynPat.identWithArgs numberKind (SynArgPats.create []))
                (asValueGetValue None "int" (SynExpr.createIdent "node")
                 |> SynExpr.pipeThroughFunction (
                     SynExpr.typeApp [ SynType.createLongIdent typeName ] (SynExpr.createIdent "enum")
                 ))
            SynMatchClause.create (SynPat.identWithArgs stringKind (SynArgPats.create [])) parseString
            SynMatchClause.create (SynPat.named "_") fail
        ]
        |> SynExpr.createMatch (SynExpr.callMethod "GetValueKind" (SynExpr.createIdent "node"))

    let createModule (namespaceId : LongIdent) (spec : JsonParseOutputSpec) (typeDefn : SynTypeDefn) =
        let (SynTypeDefn (synComponentInfo, synTypeDefnRepr, _members, _implicitCtor, _, _)) =
            typeDefn

        let (SynComponentInfo (attributes, _typeParams, _constraints, ident, _, _preferPostfix, access, _)) =
            synComponentInfo

        let typeAttributes = attributes |> List.collect _.Attributes

        let attributes =
            if spec.ExtensionMethods then
                [ SynAttribute.autoOpen ]
            else
                [ SynAttribute.requireQualifiedAccess ; SynAttribute.compilationRepresentation ]

        let xmlDoc =
            let fullyQualified = ident |> Seq.map (fun i -> i.idText) |> String.concat "."

            let description =
                if spec.ExtensionMethods then
                    "extension members"
                else
                    "methods"

            $"Module containing JSON parsing %s{description} for the %s{fullyQualified} type"
            |> PreXmlDoc.create

        let moduleName =
            if spec.ExtensionMethods then
                match ident with
                | [] -> failwith "unexpectedly got an empty identifier for record name"
                | ident ->
                    let expanded =
                        List.last ident
                        |> fun i -> i.idText
                        |> fun s -> s + "JsonParseExtension"
                        |> BacktickIdent.escape
                        |> Ident.create

                    List.take (List.length ident - 1) ident @ [ expanded ]
            else
                ident

        let info =
            SynComponentInfo.createLong moduleName
            |> SynComponentInfo.withDocString xmlDoc
            |> SynComponentInfo.setAccessibility access
            |> SynComponentInfo.addAttributes attributes

        let decl =
            match synTypeDefnRepr with
            | SynTypeDefnRepr.Simple (SynTypeDefnSimpleRepr.Record (_accessibility, fields, _range), _) ->
                fields
                |> List.map SynField.extractWithIdent
                |> JsonSerializeGenerator.inheritNumberHandling typeAttributes
                |> createRecordMaker spec ident
            | SynTypeDefnRepr.Simple (SynTypeDefnSimpleRepr.Union (_accessibility, cases, _range), _) ->
                let optionGet (i : Ident option) =
                    match i with
                    | None -> failwith "WoofWare.Myriad requires union cases to have identifiers on each field."
                    | Some i -> i

                cases
                |> List.map UnionCase.ofSynUnionCase
                |> List.map (UnionCase.mapIdentFields optionGet)
                |> createUnionMaker spec ident
            | SynTypeDefnRepr.Simple (SynTypeDefnSimpleRepr.Enum (cases, _range), _) ->
                cases
                |> List.map (fun c ->
                    match c with
                    | SynEnumCase.SynEnumCase (attrs, SynIdent.SynIdent (ident, _), _, _, _, _) ->
                        ident, attrs |> List.collect _.Attributes
                )
                |> createEnumMaker spec ident
            | _ -> failwithf "Not a record or union type"

        [ scaffolding spec ident decl ]
        |> SynModuleDecl.nestedModule info
        |> List.singleton
        |> SynModuleOrNamespace.createNamespace namespaceId

open Myriad.Core

/// Myriad generator that provides a method (possibly an extension method) for a record type,
/// containing a JSON parse function.
[<MyriadGenerator("json-parse")>]
type JsonParseGenerator () =

    interface IMyriadGenerator with
        member _.ValidInputExtensions = [ ".fs" ]

        member _.Generate (context : GeneratorContext) =
            let targetedTypes =
                MyriadParamParser.render context.AdditionalParameters
                |> Map.map (fun _ v -> v.Split '!' |> Array.toList |> List.map DesiredGenerator.Parse)

            let ast, _ =
                Ast.fromFilename context.InputFilename |> Async.RunSynchronously |> Array.head

            let relevantTypes =
                Ast.getTypes ast
                |> List.map (fun (name, defns) ->
                    defns
                    |> List.choose (fun defn ->
                        if SynTypeDefn.isRecord defn then Some defn
                        elif SynTypeDefn.isDu defn then Some defn
                        elif SynTypeDefn.isEnum defn then Some defn
                        else None
                    )
                    |> fun defns -> name, defns
                )

            let namespaceAndTypes =
                relevantTypes
                |> List.choose (fun (ns, types) ->
                    types
                    |> List.choose (fun typeDef ->
                        match SynTypeDefn.getAttribute typeof<JsonParseAttribute>.Name typeDef with
                        | None ->
                            let name = SynTypeDefn.getName typeDef |> List.map _.idText |> String.concat "."

                            match Map.tryFind name targetedTypes with
                            | Some desired ->
                                desired
                                |> List.tryPick (fun generator ->
                                    match generator with
                                    | DesiredGenerator.JsonParse arg ->
                                        let spec =
                                            {
                                                ExtensionMethods =
                                                    arg
                                                    |> Option.defaultValue
                                                        JsonParseAttribute.DefaultIsExtensionMethod
                                            }

                                        Some (typeDef, spec)
                                    | _ -> None
                                )
                            | _ -> None

                        | Some attr ->
                            let arg =
                                match SynExpr.stripOptionalParen attr.ArgExpr with
                                | SynExpr.Const (SynConst.Bool value, _) -> value
                                | SynExpr.Const (SynConst.Unit, _) -> JsonParseAttribute.DefaultIsExtensionMethod
                                | arg ->
                                    failwith
                                        $"Unrecognised argument %+A{arg} to [<%s{nameof JsonParseAttribute}>]. Literals are not supported. Use `true` or `false` (or unit) only."

                            let spec =
                                {
                                    ExtensionMethods = arg
                                }

                            Some (typeDef, spec)
                    )
                    |> function
                        | [] -> None
                        | ty -> Some (ns, ty)
                )

            let modules =
                namespaceAndTypes
                |> List.collect (fun (ns, types) ->
                    types |> List.map (fun (ty, spec) -> JsonParseGenerator.createModule ns spec ty)
                )

            Output.Ast modules
