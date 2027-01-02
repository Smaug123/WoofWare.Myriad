namespace WoofWare.Myriad.Plugins

open System
open System.Text
open Fantomas.FCS.Syntax
open WoofWare.Whippet.Fantomas

type internal JsonSerializeOutputSpec =
    {
        ExtensionMethods : bool
    }

/// https://github.com/Smaug123/WoofWare.Myriad/issues/364
/// The insane design of System.Text.Json is finally causing us to
/// do vast amounts of coding rather than merely being very annoying.
type internal JsonNodeWithNullability =
    | CannotBeNull
    | Nullable

    static member Identify (ty : SynType) : JsonNodeWithNullability =
        match ty with
        | OptionType _
        | NullableType _ -> JsonNodeWithNullability.Nullable
        | _ -> JsonNodeWithNullability.CannotBeNull

/// When to leave a field out of the JSON: System.Text.Json's enum of the same name.
[<RequireQualifiedAccess>]
type internal JsonIgnoreCondition =
    | Never
    | Always
    | WhenWritingDefault
    | WhenWritingNull
    | WhenWriting
    | WhenReading

/// How to write a number, or each number in a collection.
[<RequireQualifiedAccess>]
type internal WriteNumbers =
    | AsNumbers
    | AsStrings
    /// Write a string if this expression is true when the generated code runs.
    | AsStringsIf of SynExpr

[<RequireQualifiedAccess>]
module internal JsonSerializeGenerator =
    open Fantomas.FCS.Text.Range


    // The absolutely galaxy-brained implementation of JsonValue has `JsonValue.Parse "null"`
    // identically equal to null, so it's hard to use that type. We use `None` instead to represent
    // the JSON null value.
    let private jsonNull () = SynExpr.createIdent "None"

    let assertNotNull (boundIdent : Ident) (message : SynExpr) (body : SynExpr) : SynExpr =
        let raiseExpr =
            SynExpr.tuple [ SynExpr.CreateConst boundIdent.idText ; message ]
            |> SynExpr.applyFunction (SynExpr.createLongIdent [ "System" ; "ArgumentNullException" ])
            |> SynExpr.paren
            |> SynExpr.applyFunction (SynExpr.createIdent "raise")

        [
            SynMatchClause.create SynPat.createNull raiseExpr
            SynMatchClause.create (SynPat.namedI boundIdent) body
        ]
        |> SynExpr.createMatch (SynExpr.createIdent' boundIdent)
        |> SynExpr.paren

    /// `fun field -> JsonValue.Create<{writtenAs}> {value}`, but failing if that gives null. `fieldType` is the type of
    /// `field`.
    let private createValue (fieldType : SynType) (writtenAs : SynType) (value : SynExpr) : SynExpr * bool =
        SynExpr.createIdent "field"
        |> assertNotNull
            (Ident.create "field")
            (SynExpr.CreateConst
                $"Expected type %s{SynType.toHumanReadableString fieldType} to be non-null, but received a null value when serialising")
        |> SynExpr.createLet
            [
                SynBinding.basic
                    [ Ident.create "field" ]
                    []
                    (SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonValue" ; "Create" ]
                     |> SynExpr.typeApp [ writtenAs ]
                     |> SynExpr.applyTo value)
            ]
        |> SynExpr.createLambda "field"
        |> fun e -> e, false

    /// `fun field -> {value as a string}`, for a number. This is the same text as System.Text.Json writes.
    let private createNumberAsString (fieldType : SynType) (numberType : LongIdent) : SynExpr =
        let format =
            match List.last(numberType).idText with
            // .NET Framework loses some digits with any other format.
            | "Double"
            | "Single" -> "R"
            | _ -> "G"

        // F# doesn't let us call this method directly if the number has a unit of measure.
        SynExpr.createIdent "field"
        |> SynExpr.upcast' (SynType.createLongIdent' [ "System" ; "IFormattable" ])
        |> SynExpr.paren
        |> SynExpr.callMethodArg
            "ToString"
            (SynExpr.tuple
                [
                    SynExpr.CreateConst format
                    SynExpr.createLongIdent [ "System" ; "Globalization" ; "CultureInfo" ; "InvariantCulture" ]
                ])
        |> SynExpr.paren
        |> createValue fieldType (SynType.named "string")
        |> fst

    /// Upcast `node` to `JsonNode`, unless it already is one: F# warns of a needless upcast.
    let private asJsonNode (isJsonNode : bool) (node : SynExpr) : SynExpr =
        if isJsonNode then
            node
        else
            SynExpr.paren node
            |> SynExpr.upcast' (SynType.createLongIdent' [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonNode" ])

    /// The output of this will be an *optional* JsonNode.
    let rec serializeNodeNullable (numbers : WriteNumbers) (fieldType : SynType) : SynExpr * bool =
        match fieldType with
        | NullableType ty ->
            // fun field -> if field.HasValue then {serializeNode ty} field.Value else JsonValue.Create null
            match JsonNodeWithNullability.Identify ty with
            | JsonNodeWithNullability.Nullable ->
                failwith
                    $"We don't support nested nullable types, because we can't tell the difference between None and Some None: %s{SynType.toHumanReadableString ty}"
            | JsonNodeWithNullability.CannotBeNull ->

            let inner, innerIsJsonNode = serializeNodeNonNullable numbers ty

            SynExpr.createLongIdent [ "field" ; "Value" ]
            |> SynExpr.pipeThroughFunction inner
            |> asJsonNode innerIsJsonNode
            |> SynExpr.pipeThroughFunction (SynExpr.createIdent "Some")
            |> SynExpr.ifThenElse (SynExpr.createLongIdent [ "field" ; "HasValue" ]) (jsonNull ())
            |> SynExpr.createLambda "field"
            |> fun e -> e, innerIsJsonNode
        | OptionType ty ->
            // fun field -> match field with | None -> None | Some v -> {serializeNode ty} field |> Some
            match JsonNodeWithNullability.Identify ty with
            | JsonNodeWithNullability.Nullable ->
                failwith
                    $"We don't support nested nullable types, because we can't tell the difference between None and Some None: %s{SynType.toHumanReadableString ty}"
            | JsonNodeWithNullability.CannotBeNull ->

            let noneClause = jsonNull () |> SynMatchClause.create (SynPat.named "None")

            let someClause =
                let inner, innerIsJsonNode = serializeNodeNonNullable numbers ty

                SynExpr.pipeThroughFunction inner (SynExpr.createIdent "field")
                |> asJsonNode innerIsJsonNode
                |> SynExpr.pipeThroughFunction (SynExpr.createIdent "Some")
                |> SynMatchClause.create (SynPat.nameWithArgs "Some" [ SynPat.named "field" ])

            [ noneClause ; someClause ]
            |> SynExpr.createMatch (SynExpr.createIdent "field")
            |> SynExpr.createLambda "field"
            |> fun e -> e, true
        | _ -> failwith $"Did not recognise type %s{SynType.toHumanReadableString fieldType} as nullable"

    /// Serialise the expression `value`, which has type `fieldType`, to something we can add to a JsonObject or a
    /// JsonArray.
    and serializeNode (numbers : WriteNumbers) (fieldType : SynType) (value : SynExpr) : SynExpr =
        // Pipe the value in, so that F# knows its type before it reaches something like `field.HasValue`. This matters
        // even for a collection which has no such thing itself, as a collection inside it might.
        match JsonNodeWithNullability.Identify fieldType with
        | CannotBeNull -> SynExpr.pipeThroughFunction (fst (serializeNodeNonNullable numbers fieldType)) value
        | Nullable ->
            value
            |> SynExpr.pipeThroughFunction (fst (serializeNodeNullable numbers fieldType))
            |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "toObj" ])

    /// Given `input.Ident`, for example, choose how to add it to the ambient `node`.
    /// The result is a line like `(fun ident -> InnerType.toJsonNode ident)` or `(fun ident -> JsonValue.Create ident)`.
    /// Returns also a bool which is true if the resulting SynExpr represents something of type JsonNode.
    and serializeNodeNonNullable (numbers : WriteNumbers) (fieldType : SynType) : SynExpr * bool =
        // TODO: serialization format for DateTime etc
        match fieldType with
        | OptionType _
        | NullableType _ ->
            failwith $"Tried to treat the type %s{SynType.toHumanReadableString fieldType} as non-nullable"
        | NumberType numberType
        | Measure (_, numberType) ->
            let asNumber, _ = SynExpr.createIdent "field" |> createValue fieldType fieldType

            match (List.last numberType).idText, numbers with
            // System.Text.Json doesn't allow the attribute on a `bool`.
            | "Boolean", _
            | _, WriteNumbers.AsNumbers -> asNumber
            | _, WriteNumbers.AsStrings -> createNumberAsString fieldType numberType
            | _, WriteNumbers.AsStringsIf condition ->
                // fun field -> if {condition} then field |> {asString} else field |> {asNumber}
                let writeWith (write : SynExpr) : SynExpr =
                    SynExpr.createIdent "field" |> SynExpr.pipeThroughFunction write

                writeWith (createNumberAsString fieldType numberType)
                |> SynExpr.ifThenElse condition (writeWith asNumber)
                |> SynExpr.createLambda "field"
            |> fun e -> e, false
        | DateOnly
        | DateTime
        | PrimitiveType _
        | Guid
        | Uri ->
            // JsonValue.Create<type> field
            SynExpr.createIdent "field" |> createValue fieldType fieldType
        | BigInt ->
            // JsonValue.Create<BigInteger> serialises BigInteger's public properties as an object.
            // Parse its invariant decimal representation to force a JSON numeric node instead.
            SynExpr.createIdent "value"
            |> SynExpr.callMethodArg
                "ToString"
                (SynExpr.tuple
                    [
                        SynExpr.CreateConst "D"
                        SynExpr.createLongIdent [ "System" ; "Globalization" ; "CultureInfo" ; "InvariantCulture" ]
                    ])
            |> SynExpr.paren
            |> SynExpr.applyFunction (
                SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonNode" ; "Parse" ]
            )
            |> fun parsed ->
                assertNotNull
                    (Ident.create "node")
                    (SynExpr.CreateConst "Invariant BigInteger text unexpectedly parsed as JSON null.")
                    (SynExpr.createIdent "node")
                |> SynExpr.createLet [ SynBinding.basic [ Ident.create "node" ] [] parsed ]
            |> SynExpr.createLet
                [
                    SynExpr.createIdent "field"
                    |> SynExpr.typeAnnotate fieldType
                    |> SynBinding.basic [ Ident.create "value" ] []
                ]
            |> SynExpr.createLambda "field"
            |> fun expr -> expr, true
        | DateTimeOffset ->
            // JsonValue.Create<string> (field.ToString "o")
            SynExpr.createIdent "field"
            |> SynExpr.callMethodArg "ToString" (SynExpr.CreateConst "o")
            |> SynExpr.paren
            |> createValue fieldType (SynType.named "string")
        | ArrayType ty
        | ListType ty ->
            // fun field ->
            //     let arr = JsonArray ()
            //     for mem in field do arr.Add ({serializeNode} mem)
            //     arr
            [
                SynExpr.ForEach (
                    DebugPointAtFor.Yes range0,
                    DebugPointAtInOrTo.Yes range0,
                    SeqExprOnly.SeqExprOnly false,
                    true,
                    SynPat.named "mem",
                    SynExpr.createIdent "field",
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "arr" ; "Add" ])
                        (SynExpr.paren (serializeNode numbers ty (SynExpr.createIdent "mem"))),
                    range0
                )
                SynExpr.createIdent "arr"
            ]
            |> SynExpr.sequential
            |> SynExpr.createLet
                [
                    SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonArray" ]
                    |> SynExpr.applyTo (SynExpr.CreateConst ())
                    |> SynBinding.basic [ Ident.create "arr" ] []
                ]
            |> SynExpr.createLambda "field"
            |> fun e -> e, false
        | IDictionaryType (keyType, valueType)
        | DictionaryType (keyType, valueType)
        | IReadOnlyDictionaryType (keyType, valueType)
        | MapType (keyType, valueType) ->
            // fun field ->
            //    let ret = JsonObject ()
            //    for (KeyValue(key, value)) in field do
            //        ret.Add ({key as a string}, {serializeNode} value)
            //    ret
            // TODO: this is a bit dubious, because user-defined types will
            // by default have non-null ToString
            let keyAsString, keyIsNonNull =
                match keyType with
                | String -> SynExpr.createIdent "key", true
                | Uri ->
                    // `ToString` would change the escapes in it. Without the annotation, F# doesn't yet know the type of
                    // `key` if this map is inside another collection.
                    SynExpr.createIdent "key"
                    |> SynExpr.typeAnnotate keyType
                    |> SynExpr.paren
                    |> SynExpr.dotGet "OriginalString",
                    true
                | _ ->
                    SynExpr.createLongIdent [ "key" ; "ToString" ]
                    |> SynExpr.applyTo (SynExpr.CreateConst ()),
                    false

            [
                SynExpr.ForEach (
                    DebugPointAtFor.Yes range0,
                    DebugPointAtInOrTo.Yes range0,
                    SeqExprOnly.SeqExprOnly false,
                    true,
                    SynPat.paren (SynPat.nameWithArgs "KeyValue" [ SynPat.named "key" ; SynPat.named "value" ]),
                    SynExpr.createIdent "field",
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "ret" ; "Add" ])
                        (SynExpr.tuple
                            [
                                SynExpr.createIdent "key"
                                |> if keyIsNonNull then
                                       id
                                   else
                                       assertNotNull
                                           (Ident.create "key")
                                           (SynExpr.CreateConst
                                               "A map key unexpectedly yielded null when we `ToString`'ed it. Map keys must yield non-null strings on `ToString`.")

                                serializeNode numbers valueType (SynExpr.createIdent "value")
                            ])
                    |> SynExpr.createLet [ SynBinding.basic [ Ident.create "key" ] [] keyAsString ],
                    range0
                )
                SynExpr.createIdent "ret"
            ]
            |> SynExpr.sequential
            |> SynExpr.createLet
                [
                    SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonObject" ]
                    |> SynExpr.applyTo (SynExpr.CreateConst ())
                    |> SynBinding.basic [ Ident.create "ret" ] []
                ]
            |> SynExpr.createLambda "field"
            |> fun e -> e, false
        | JsonNode ->
            let jsonNodeType =
                SynType.createLongIdent' [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonNode" ]

            [
                SynExpr.createLongIdent [ "Unchecked" ; "defaultof" ]
                |> SynExpr.typeApp [ jsonNodeType ]
                |> SynMatchClause.create SynPat.createNull
                SynExpr.createIdent "node"
                |> SynExpr.typeAnnotate jsonNodeType
                |> SynExpr.paren
                |> SynExpr.callMethod "DeepClone"
                |> SynMatchClause.create (SynPat.named "_")
            ]
            |> SynExpr.createMatch (
                SynExpr.createIdent "node"
                |> SynExpr.pipeThroughFunction (SynExpr.createIdent "box")
            )
            |> SynExpr.createLambda "node"
            |> fun expr -> expr, true
        | UnitType ->
            SynExpr.createLambda
                "value"
                (SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonObject" ]
                 |> SynExpr.applyTo (SynExpr.CreateConst ())),
            false
        | _ ->
            // {type}.toJsonNode
            let typeName =
                match fieldType with
                | SynType.LongIdent ident -> ident.LongIdent
                | _ -> failwith $"Unrecognised type: %+A{fieldType}"

            SynExpr.createLongIdent' (typeName @ [ Ident.create "toJsonNode" ]), true

    let private trySerializeNonNullableNodeToJsonString (fieldType : SynType) : SynExpr option =
        match fieldType with
        | BigInt ->
            SynExpr.createIdent "value"
            |> SynExpr.callMethodArg
                "ToString"
                (SynExpr.tuple
                    [
                        SynExpr.CreateConst "D"
                        SynExpr.createLongIdent [ "System" ; "Globalization" ; "CultureInfo" ; "InvariantCulture" ]
                    ])
            |> SynExpr.createLet
                [
                    SynExpr.createIdent "field"
                    |> SynExpr.typeAnnotate fieldType
                    |> SynBinding.basic [ Ident.create "value" ] []
                ]
            |> SynExpr.createLambda "field"
            |> Some
        | JsonNode ->
            SynExpr.createIdent "node"
            |> SynExpr.typeAnnotate (SynType.createLongIdent' [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonNode" ])
            |> SynExpr.paren
            |> SynExpr.callMethod "ToJsonString"
            |> SynExpr.createLambda "node"
            |> Some
        | _ -> None

    /// Avoid constructing an intermediate JsonNode when an HTTP request body already has a direct JSON-text form.
    let trySerializeNodeToJsonString (fieldType : SynType) : SynExpr option =
        match fieldType with
        | OptionType ty ->
            trySerializeNonNullableNodeToJsonString ty
            |> Option.map (fun serialize ->
                [
                    SynMatchClause.create (SynPat.named "None") (SynExpr.CreateConst "null")
                    SynExpr.createIdent "field"
                    |> SynExpr.applyFunction serialize
                    |> SynMatchClause.create (SynPat.nameWithArgs "Some" [ SynPat.named "field" ])
                ]
                |> SynExpr.createMatch (SynExpr.createIdent "field")
                |> SynExpr.createLambda "field"
            )
        | NullableType ty ->
            trySerializeNonNullableNodeToJsonString ty
            |> Option.map (fun serialize ->
                SynExpr.createLongIdent [ "field" ; "Value" ]
                |> SynExpr.applyFunction serialize
                |> SynExpr.ifThenElse (SynExpr.createLongIdent [ "field" ; "HasValue" ]) (SynExpr.CreateConst "null")
                |> SynExpr.createLambda "field"
            )
        | _ -> trySerializeNonNullableNodeToJsonString fieldType

    /// Fail if a `[<JsonConverter>]` attribute is on this field, unless `isSupported` holds of that attribute's argument.
    /// We know nothing about the converter, so we'd write or expect different JSON from the JSON that it does.
    let refuseJsonConverter
        (isSupported : SynExpr -> bool)
        (typeName : LongIdent)
        (field : SynFieldData<Ident>)
        : unit
        =
        field.Attrs
        |> List.filter (AstHelper.isAttributeNamed "JsonConverter")
        |> List.iter (fun attr ->
            if not (isSupported attr.ArgExpr) then
                let typeName = typeName |> List.map _.idText |> String.concat "."

                failwith
                    $"[<JsonConverter>] on the field '%s{field.Ident.idText}' of the type '%s{typeName}' is not supported: the generated code wouldn't use the converter."
        )

    /// propertyName is probably a string literal, but it could be a [<Literal>] variable
    /// `node.Add ({propertyName}, {toJsonNode})`
    let createSerializeRhsRecord
        (numbers : WriteNumbers)
        (propertyName : SynExpr)
        (fieldId : Ident)
        (fieldType : SynType)
        : SynExpr
        =
        let isNullableField =
            match JsonNodeWithNullability.Identify fieldType with
            | CannotBeNull -> false
            | Nullable -> true

        let serialised =
            if isNullableField then
                let value =
                    serializeNodeNullable numbers fieldType
                    |> fst
                    |> SynExpr.pipeThroughFunction (SynExpr.createLongIdent [ "Option" ; "toObj" ])

                SynExpr.pipeThroughFunction value (SynExpr.createLongIdent' [ Ident.create "input" ; fieldId ])
            else
                let value = serializeNodeNonNullable numbers fieldType |> fst
                SynExpr.pipeThroughFunction value (SynExpr.createLongIdent' [ Ident.create "input" ; fieldId ])

        [ propertyName ; SynExpr.paren serialised ]
        |> SynExpr.tuple
        |> SynExpr.applyFunction (SynExpr.createLongIdent [ "node" ; "Add" ])

    let getPropertyName (fieldId : Ident) (attrs : SynAttribute list) : SynExpr =
        let propertyNameAttr =
            attrs |> List.tryFind (AstHelper.isAttributeNamed "JsonPropertyName")

        match propertyNameAttr with
        | None ->
            let sb = StringBuilder fieldId.idText.Length
            sb.Append (Char.ToLowerInvariant fieldId.idText.[0]) |> ignore

            if fieldId.idText.Length > 1 then
                sb.Append fieldId.idText.[1..] |> ignore

            sb.ToString () |> StringConstant.create
        | Some name -> StringConstant.escapeWithin name.ArgExpr

    /// Whether System.Text.Json uses the `[<JsonNumberHandling>]` of a record for a field of this type. The type has to be
    /// a number, or a collection of them, and each number can be in a Nullable. Anything more deeply nested doesn't count,
    /// and nor does an option or an array of bytes.
    let private usesNumberHandlingOfRecord (fieldType : SynType) : bool =
        let isNumber (ty : SynType) : bool =
            match ty with
            | NumberType name
            | Measure (_, name)
            | NullableType (NumberType name)
            | NullableType (Measure (_, name)) -> (List.last name).idText <> "Boolean"
            | _ -> false

        match fieldType with
        // System.Text.Json writes this as a string in base 64. We don't, but there's no sense in quoting each byte.
        | ArrayType (NumberType name)
        | ArrayType (Measure (_, name)) when (List.last name).idText = "Byte" -> false
        | ListType element
        | ArrayType element
        | IDictionaryType (_, element)
        | DictionaryType (_, element)
        | IReadOnlyDictionaryType (_, element)
        | MapType (_, element) -> isNumber element
        | ty -> isNumber ty

    /// If a record has a `[<JsonNumberHandling>]` attribute, then give it to each field which that attribute affects and
    /// which doesn't have its own.
    let inheritNumberHandling
        (recordAttrs : SynAttribute list)
        (fields : SynFieldData<Ident> list)
        : SynFieldData<Ident> list
        =
        let isNumberHandling = AstHelper.isAttributeNamed "JsonNumberHandling"

        match recordAttrs |> List.tryFind isNumberHandling with
        | None -> fields
        | Some attr ->
            fields
            |> List.map (fun field ->
                if
                    List.exists isNumberHandling field.Attrs
                    || not (usesNumberHandlingOfRecord field.Type)
                then
                    field
                else
                    { field with
                        Attrs = attr :: field.Attrs
                    }
            )

    /// Which flags this expression has, such as `JsonNumberHandling.WriteAsString ||| JsonNumberHandling.Strict`.
    /// None if we can't tell, because there's a constant in it, for example.
    let rec private getNumberHandlingFlags (expr : SynExpr) : string list option =
        match SynExpr.stripOptionalParen expr with
        | SynExpr.LongIdent (_, SynLongIdent (ident, _, _), _, _) ->
            match ident |> List.rev |> List.map _.idText with
            | ("Strict" | "AllowReadingFromString" | "WriteAsString" | "AllowNamedFloatingPointLiterals" as flag) :: "JsonNumberHandling" :: _ ->
                Some [ flag ]
            | _ -> None
        | SynExpr.App (_, _, SynExpr.App (_, true, SynExpr.LongIdent (longDotId = op), left, _), right, _) when
            SynLongIdent.toString op = "op_BitwiseOr"
            ->
            match getNumberHandlingFlags left, getNumberHandlingFlags right with
            | Some left, Some right -> Some (left @ right)
            | _ -> None
        | _ -> None

    /// The argument of a `[<JsonNumberHandling>]` attribute, without any parentheses around it.
    let getNumberHandlingArg (attr : SynAttribute) : SynExpr =
        match SynExpr.stripOptionalParen attr.ArgExpr with
        // `handling = value` names the argument of the constructor.
        | SynExpr.App (_, _, SynExpr.App (_, true, SynExpr.LongIdent (longDotId = op), SynExpr.Ident name, _), value, _) when
            SynLongIdent.toString op = "op_Equality" && name.idText = "handling"
            ->
            SynExpr.stripOptionalParen value
        | arg -> arg

    /// What the `[<JsonNumberHandling>]` attribute says about writing numbers.
    let getWriteNumbers (attrs : SynAttribute list) : WriteNumbers =
        match attrs |> List.tryFind (AstHelper.isAttributeNamed "JsonNumberHandling") with
        | None -> WriteNumbers.AsNumbers
        | Some attr ->

        let arg = getNumberHandlingArg attr

        match getNumberHandlingFlags arg with
        | Some flags ->
            if List.contains "WriteAsString" flags then
                WriteNumbers.AsStrings
            else
                WriteNumbers.AsNumbers
        | None ->
            let numberHandling =
                [ "System" ; "Text" ; "Json" ; "Serialization" ; "JsonNumberHandling" ]

            // (({arg}) : JsonNumberHandling).HasFlag (JsonNumberHandling.WriteAsString)
            SynExpr.paren arg
            |> SynExpr.typeAnnotate (SynType.createLongIdent' numberHandling)
            |> SynExpr.paren
            |> SynExpr.callMethodArg
                "HasFlag"
                (SynExpr.createLongIdent (numberHandling @ [ "WriteAsString" ]) |> SynExpr.paren)
            |> WriteNumbers.AsStringsIf

    let getIsJsonExtension (attrs : SynAttribute list) : bool =
        attrs
        |> List.tryFind (AstHelper.isAttributeNamed "JsonExtensionData")
        |> Option.isSome

    /// Fail because we can't do what the `[<JsonIgnore>]` attribute on this field says.
    let refuseJsonIgnore (typeName : LongIdent) (field : SynFieldData<Ident>) (reason : string) : 'a =
        let typeName = typeName |> List.map _.idText |> String.concat "."
        failwith $"[<JsonIgnore>] on the field '%s{field.Ident.idText}' of the type '%s{typeName}' %s{reason}"

    /// What this field's `[<JsonIgnore>]` attribute says. This is `Never` if it doesn't have the attribute.
    let getIgnoreCondition (typeName : LongIdent) (field : SynFieldData<Ident>) : JsonIgnoreCondition =
        // `[<field : JsonIgnore>]` is an attribute of the private field which holds the value. System.Text.Json doesn't
        // look there.
        let isOnProperty (attr : SynAttribute) : bool =
            match attr.Target with
            | None -> true
            | Some target -> target.idText = "property"

        let attr =
            field.Attrs
            |> List.tryFind (fun attr -> AstHelper.isAttributeNamed "JsonIgnore" attr && isOnProperty attr)

        match attr with
        | None -> JsonIgnoreCondition.Never
        | Some attr ->

        let refuse () =
            refuseJsonIgnore
                typeName
                field
                "has an argument that we don't understand. We only understand `Condition = JsonIgnoreCondition.Foo`, where `Foo` is the name of a condition."

        match SynExpr.stripOptionalParen attr.ArgExpr with
        | SynExpr.Const (SynConst.Unit, _) -> JsonIgnoreCondition.Always
        // Condition = {condition}
        | SynExpr.App (_, _, SynExpr.App (_, true, _, SynExpr.Ident property, _), condition, _) when
            property.idText = "Condition"
            ->
            match SynExpr.stripOptionalParen condition with
            | SynExpr.LongIdent (_, SynLongIdent (ident, _, _), _, _) ->
                match ident |> List.rev |> List.map _.idText with
                | "Never" :: "JsonIgnoreCondition" :: _ -> JsonIgnoreCondition.Never
                | "Always" :: "JsonIgnoreCondition" :: _ -> JsonIgnoreCondition.Always
                | "WhenWritingDefault" :: "JsonIgnoreCondition" :: _ -> JsonIgnoreCondition.WhenWritingDefault
                | "WhenWritingNull" :: "JsonIgnoreCondition" :: _ -> JsonIgnoreCondition.WhenWritingNull
                | "WhenWriting" :: "JsonIgnoreCondition" :: _ -> JsonIgnoreCondition.WhenWriting
                | "WhenReading" :: "JsonIgnoreCondition" :: _ -> JsonIgnoreCondition.WhenReading
                | _ -> refuse ()
            | _ -> refuse ()
        | _ -> refuse ()

    /// Do `write`, which adds this field to the JSON, unless the field is null and its `[<JsonIgnore>]` attribute says
    /// to leave out a null.
    let private unlessIgnoredNull
        (typeName : LongIdent)
        (field : SynFieldData<Ident>)
        (condition : JsonIgnoreCondition)
        (write : SynExpr)
        : SynExpr
        =
        let leavesOutNull =
            match condition, field.Type with
            | JsonIgnoreCondition.WhenWritingNull, _
            | JsonIgnoreCondition.WhenWritingDefault, OptionType _
            | JsonIgnoreCondition.WhenWritingDefault, NullableType _
            | JsonIgnoreCondition.WhenWritingDefault, JsonNode -> true
            | JsonIgnoreCondition.WhenWritingDefault, _ ->
                refuseJsonIgnore
                    typeName
                    field
                    "has the condition WhenWritingDefault, which we only support on an option, a Nullable or a JsonNode."
            | _ -> false

        if leavesOutNull then
            // This works for an option and a Nullable too: `box` turns None, and a Nullable with no value, into null.
            let isNull =
                SynExpr.createLongIdent' [ Ident.create "input" ; field.Ident ]
                |> SynExpr.applyFunction (SynExpr.createIdent "box")
                |> SynExpr.paren
                |> SynExpr.applyFunction (SynExpr.createIdent "isNull")

            SynExpr.ifThenElse isNull write (SynExpr.CreateConst ())
        else
            write

    /// Fail if two of these have the same JSON name, as System.Text.Json does. `kind` says what they are.
    ///
    /// We don't know the value of a constant in `[<JsonPropertyName>]`, so we only notice if two of them use the same
    /// constant.
    let private refuseSameName (parent : LongIdent) (kind : string) (things : (Ident * SynAttribute list) list) : unit =
        things
        |> List.choose (fun (ident, attrs) ->
            match getPropertyName ident attrs |> SynExpr.stripOptionalParen with
            | SynExpr.Const (SynConst.String (text = name), _) -> Some ($"\"%s{name}\"", ident.idText)
            | SynExpr.Ident name -> Some (name.idText, ident.idText)
            | SynExpr.LongIdent (longDotId = name) -> Some (SynLongIdent.toString name, ident.idText)
            | _ -> None
        )
        |> List.groupBy fst
        |> List.iter (fun (name, things) ->
            match things with
            | (_, first) :: (_, second) :: _ ->
                let parent = parent |> List.map _.idText |> String.concat "."

                failwith
                    $"The %s{kind}s '%s{first}' and '%s{second}' of '%s{parent}' have the same name in JSON: %s{name}. Each one needs its own name, which you can choose with [<JsonPropertyName>]."
            | _ -> ()
        )

    let refuseFieldsWithSameName (typeName : LongIdent) (fields : SynFieldData<Ident> list) : unit =
        fields
        |> List.filter (fun field ->
            // System.Text.Json allows two fields to have the same name if it ignores one of them.
            let isIgnored = getIgnoreCondition typeName field = JsonIgnoreCondition.Always

            // The name of the field which holds the extension data isn't in the JSON.
            not (isIgnored || getIsJsonExtension field.Attrs)
        )
        |> List.map (fun field -> field.Ident, field.Attrs)
        |> refuseSameName typeName "field"

    let refuseCasesWithSameName (typeName : LongIdent) (cases : UnionCase<Ident> list) : unit =
        cases
        |> List.map (fun case -> case.Name, case.Attributes)
        |> refuseSameName typeName "case"

        for case in cases do
            case.Fields
            |> List.map (fun field -> field.Ident, field.Attrs)
            |> refuseSameName (typeName @ [ case.Name ]) "field"

    /// `populateNode` will be inserted before we return the `node` variable.
    ///
    /// That is, we give you access to a `JsonObject` called `node`,
    /// and you have access to a variable `inputArgName` which is of type `typeName`.
    /// Your job is to provide a `populateNode` expression which has the side effect
    /// of mutating `node` to faithfully reflect the value of `inputArgName`.
    let scaffolding
        (spec : JsonSerializeOutputSpec)
        (typeName : LongIdent)
        (inputArgName : Ident)
        (populateNode : SynExpr)
        : SynModuleDecl
        =
        let xmlDoc = PreXmlDoc.create "Serialize to a JSON node"

        let returnInfo =
            SynLongIdent.createS' [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonNode" ]
            |> SynType.LongIdent

        let functionName = Ident.create "toJsonNode"

        let assignments =
            [
                populateNode
                SynExpr.Upcast (SynExpr.createIdent "node", SynType.Anon range0, range0)
            ]
            |> SynExpr.sequential
            |> SynExpr.createLet
                [
                    SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonObject" ]
                    |> SynExpr.applyTo (SynExpr.CreateConst ())
                    |> SynBinding.basic [ Ident.create "node" ] []
                ]

        let pattern =
            SynPat.namedI inputArgName
            |> SynPat.annotateType (SynType.LongIdent (SynLongIdent.create typeName))

        if spec.ExtensionMethods then
            let componentInfo =
                SynComponentInfo.createLong typeName
                |> SynComponentInfo.withDocString (PreXmlDoc.create "Extension methods for JSON parsing")

            let memberDef =
                assignments
                |> SynBinding.basic [ functionName ] [ pattern ]
                |> SynBinding.withXmlDoc xmlDoc
                |> SynBinding.withReturnAnnotation returnInfo
                |> SynMemberDefn.staticMember

            let containingType =
                SynTypeDefnRepr.augmentation ()
                |> SynTypeDefn.create componentInfo
                |> SynTypeDefn.withMemberDefns [ memberDef ]

            SynModuleDecl.Types ([ containingType ], range0)
        else
            assignments
            |> SynBinding.basic [ functionName ] [ pattern ]
            |> SynBinding.withReturnAnnotation returnInfo
            |> SynBinding.withXmlDoc xmlDoc
            |> SynModuleDecl.createLet

    /// Fail if more than one of these fields has `[<JsonExtensionData>]`, as System.Text.Json does.
    let refuseTwoExtensionFields (typeName : LongIdent) (fields : SynFieldData<Ident> list) : unit =
        match fields |> List.filter (fun field -> getIsJsonExtension field.Attrs) with
        | first :: second :: _ ->
            let typeName = typeName |> List.map _.idText |> String.concat "."

            failwith
                $"The fields '%s{first.Ident.idText}' and '%s{second.Ident.idText}' of the type '%s{typeName}' both have [<JsonExtensionData>]. Only one field can hold the extension data."
        | _ -> ()

    let recordModule (spec : JsonSerializeOutputSpec) (typeName : LongIdent) (fields : SynFieldData<Ident> list) =
        refuseTwoExtensionFields typeName fields

        fields
        |> List.choose (fun fieldData ->
            match getIgnoreCondition typeName fieldData with
            | JsonIgnoreCondition.Always
            | JsonIgnoreCondition.WhenWriting -> None
            | condition ->

            refuseJsonConverter (fun _ -> false) typeName fieldData
            let propertyName = getPropertyName fieldData.Ident fieldData.Attrs
            let isJsonExtension = getIsJsonExtension fieldData.Attrs
            let numbers = getWriteNumbers fieldData.Attrs

            if isJsonExtension then
                let valType =
                    match fieldData.Type with
                    | DictionaryType (String, v) -> v
                    | _ -> failwith "Expected JsonExtensionData to be a Dictionary<string, something>"

                let serialised = serializeNode numbers valType (SynExpr.createIdent "value")

                SynExpr.createIdent "node"
                |> SynExpr.callMethodArg "Add" (SynExpr.tuple [ SynExpr.createIdent "key" ; serialised ])
                |> SynExpr.createForEach
                    (SynPat.identWithArgs
                        [ Ident.create "KeyValue" ]
                        (SynArgPats.create [ SynPat.named "key" ; SynPat.named "value" ]))
                    (SynExpr.createLongIdent' [ Ident.create "input" ; fieldData.Ident ])
            else
                createSerializeRhsRecord numbers propertyName fieldData.Ident fieldData.Type
            |> unlessIgnoredNull typeName fieldData condition
            |> Some
        )
        |> function
            | [] -> SynExpr.CreateConst ()
            | writes -> SynExpr.sequential writes
        |> fun expr -> SynExpr.Do (expr, range0)

    let unionModule (spec : JsonSerializeOutputSpec) (typeName : LongIdent) (cases : SynUnionCase list) =
        let inputArg = Ident.create "input"
        let fields = cases |> List.map UnionCase.ofSynUnionCase

        fields
        |> List.map (fun unionCase ->
            let propertyName = getPropertyName unionCase.Name unionCase.Attributes

            let caseNames = unionCase.Fields |> List.mapi (fun i _ -> $"arg%i{i}")

            let argPats = SynArgPats.createNamed caseNames

            let pattern =
                SynPat.LongIdent (
                    SynLongIdent.create (typeName @ [ unionCase.Name ]),
                    None,
                    None,
                    argPats,
                    None,
                    range0
                )

            let typeLine =
                [
                    SynExpr.CreateConst "type"
                    SynExpr.applyFunction
                        (SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonValue" ; "Create" ])
                        propertyName
                ]
                |> SynExpr.tuple
                |> SynExpr.applyFunction (SynExpr.createLongIdent [ "node" ; "Add" ])

            let dataNode =
                SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonObject" ]
                |> SynExpr.applyTo (SynExpr.CreateConst ())
                |> SynBinding.basic [ Ident.create "dataNode" ] []

            let dataBindings =
                (unionCase.Fields, caseNames)
                ||> List.zip
                |> List.map (fun (fieldData, caseName) ->
                    let propertyName = getPropertyName (Option.get fieldData.Ident) fieldData.Attrs

                    let node =
                        serializeNode WriteNumbers.AsNumbers fieldData.Type (SynExpr.createIdent caseName)

                    [ propertyName ; node ]
                    |> SynExpr.tuple
                    |> SynExpr.applyFunction (SynExpr.createLongIdent [ "dataNode" ; "Add" ])
                )

            let assignToNode =
                [ SynExpr.CreateConst "data" ; SynExpr.createIdent "dataNode" ]
                |> SynExpr.tuple
                |> SynExpr.applyFunction (SynExpr.createLongIdent [ "node" ; "Add" ])

            let dataNode =
                SynExpr.sequential (dataBindings @ [ assignToNode ])
                |> SynExpr.createLet [ dataNode ]

            let action =
                [
                    yield typeLine
                    if not dataBindings.IsEmpty then
                        yield dataNode
                ]
                |> SynExpr.sequential

            SynMatchClause.create pattern action
        )
        |> SynExpr.createMatch (SynExpr.createIdent' inputArg)

    let enumModule
        (spec : JsonSerializeOutputSpec)
        (typeName : LongIdent)
        (cases : (Ident * SynExpr) list)
        : SynModuleDecl
        =
        let fail =
            SynExpr.CreateConst "Unrecognised value for enum: %O"
            |> SynExpr.applyFunction (SynExpr.createIdent "sprintf")
            |> SynExpr.applyTo (SynExpr.createIdent "v")
            |> SynExpr.paren
            |> SynExpr.applyFunction (SynExpr.createIdent "failwith")

        let body =
            cases
            |> List.map (fun (caseName, value) ->
                value
                |> SynExpr.applyFunction (
                    SynExpr.createLongIdent [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonValue" ; "Create" ]
                )
                |> SynMatchClause.create (SynPat.identWithArgs (typeName @ [ caseName ]) (SynArgPats.create []))
            )
            |> fun l -> l @ [ SynMatchClause.create (SynPat.named "v") fail ]
            |> SynExpr.createMatch (SynExpr.createIdent "input")

        let xmlDoc = PreXmlDoc.create "Serialize to a JSON node"

        let returnInfo =
            SynLongIdent.createS' [ "System" ; "Text" ; "Json" ; "Nodes" ; "JsonNode" ]
            |> SynType.LongIdent

        let functionName = Ident.create "toJsonNode"

        let pattern =
            SynPat.named "input"
            |> SynPat.annotateType (SynType.LongIdent (SynLongIdent.create typeName))

        if spec.ExtensionMethods then
            let componentInfo =
                SynComponentInfo.createLong typeName
                |> SynComponentInfo.withDocString (PreXmlDoc.create "Extension methods for JSON parsing")

            let memberDef =
                body
                |> SynBinding.basic [ functionName ] [ pattern ]
                |> SynBinding.withXmlDoc xmlDoc
                |> SynBinding.withReturnAnnotation returnInfo
                |> SynMemberDefn.staticMember

            let containingType =
                SynTypeDefnRepr.augmentation ()
                |> SynTypeDefn.create componentInfo
                |> SynTypeDefn.withMemberDefns [ memberDef ]

            SynModuleDecl.Types ([ containingType ], range0)
        else
            body
            |> SynBinding.basic [ functionName ] [ pattern ]
            |> SynBinding.withReturnAnnotation returnInfo
            |> SynBinding.withXmlDoc xmlDoc
            |> SynModuleDecl.createLet

    let createModule
        (namespaceId : LongIdent)
        (opens : SynOpenDeclTarget list)
        (spec : JsonSerializeOutputSpec)
        (typeDefn : SynTypeDefn)
        =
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

            $"Module containing JSON serializing %s{description} for the %s{fullyQualified} type"
            |> PreXmlDoc.create

        let moduleName =
            if spec.ExtensionMethods then
                match ident with
                | [] -> failwith "unexpectedly got an empty identifier for type name"
                | ident ->
                    let expanded =
                        List.last ident
                        |> fun i -> i.idText
                        |> fun s -> s + "JsonSerializeExtension"
                        |> BacktickIdent.escape
                        |> Ident.create

                    List.take (List.length ident - 1) ident @ [ expanded ]
            else
                ident

        let info =
            SynComponentInfo.createLong moduleName
            |> SynComponentInfo.addAttributes attributes
            |> SynComponentInfo.setAccessibility access
            |> SynComponentInfo.withDocString xmlDoc

        let decls =
            match synTypeDefnRepr with
            | SynTypeDefnRepr.Simple (SynTypeDefnSimpleRepr.Record (_accessibility, recordFields, _range), _) ->
                let recordFields =
                    recordFields
                    |> List.map SynField.extractWithIdent
                    |> inheritNumberHandling typeAttributes

                refuseFieldsWithSameName ident recordFields

                recordModule spec ident recordFields
                |> scaffolding spec ident (Ident.create "input")
            | SynTypeDefnRepr.Simple (SynTypeDefnSimpleRepr.Union (_accessibility, unionFields, _range), _) ->
                unionFields
                |> List.map (UnionCase.ofSynUnionCase >> UnionCase.mapIdentFields Option.get)
                |> refuseCasesWithSameName ident

                unionModule spec ident unionFields
                |> scaffolding spec ident (Ident.create "input")
            | SynTypeDefnRepr.Simple (SynTypeDefnSimpleRepr.Enum (cases, _range), _) ->
                cases
                |> List.map (fun c ->
                    match c with
                    | SynEnumCase.SynEnumCase (_, SynIdent.SynIdent (ident, _), value, _, _, _) -> ident, value
                )
                |> enumModule spec ident
            | ty -> failwithf "Unsupported type: got %O" ty

        [
            yield! opens |> List.map SynModuleDecl.openAny
            yield decls |> List.singleton |> SynModuleDecl.nestedModule info
        ]
        |> SynModuleOrNamespace.createNamespace namespaceId

open Myriad.Core

/// Myriad generator that provides a method (possibly an extension method) for a record type,
/// containing a JSON serialization function.
[<MyriadGenerator("json-serialize")>]
type JsonSerializeGenerator () =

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
                        match SynTypeDefn.getAttribute typeof<JsonSerializeAttribute>.Name typeDef with
                        | None ->
                            let name = SynTypeDefn.getName typeDef |> List.map _.idText |> String.concat "."

                            match Map.tryFind name targetedTypes with
                            | Some desired ->
                                desired
                                |> List.tryPick (fun generator ->
                                    match generator with
                                    | DesiredGenerator.JsonSerialize arg ->
                                        let spec =
                                            {
                                                ExtensionMethods =
                                                    arg
                                                    |> Option.defaultValue
                                                        JsonSerializeAttribute.DefaultIsExtensionMethod
                                            }

                                        Some (typeDef, spec)
                                    | _ -> None
                                )
                            | _ -> None

                        | Some attr ->
                            let arg =
                                match SynExpr.stripOptionalParen attr.ArgExpr with
                                | SynExpr.Const (SynConst.Bool value, _) -> value
                                | SynExpr.Const (SynConst.Unit, _) -> JsonSerializeAttribute.DefaultIsExtensionMethod
                                | arg ->
                                    failwith
                                        $"Unrecognised argument %+A{arg} to [<%s{nameof JsonSerializeAttribute}>]. Literals are not supported. Use `true` or `false` (or unit) only."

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
                    let opens = AstHelper.extractOpensForNamespace ns ast

                    types
                    |> List.map (fun (ty, spec) -> JsonSerializeGenerator.createModule ns opens spec ty)
                )

            Output.Ast modules
