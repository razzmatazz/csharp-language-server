/// Small helpers for building and reading System.Text.Json nodes.
module CSharpLanguageServer.Perf.Json

open System.Collections.Generic
open System.Text.Json
open System.Text.Json.Nodes

let private compact = JsonSerializerOptions(WriteIndented = false)
let private indented = JsonSerializerOptions(WriteIndented = true)

/// Serialize any value (anonymous records included) to a JSON node.
let node (value: obj) : JsonNode = JsonSerializer.SerializeToNode(value)

let jstr (s: string) : JsonNode = JsonValue.Create(s)

let jnum (n: float) : JsonNode = JsonValue.Create(n)

let jint (n: int) : JsonNode = JsonValue.Create(n)

let jbool (b: bool) : JsonNode = JsonValue.Create(b)

let jobj (props: (string * JsonNode) seq) : JsonObject =
    let o = JsonObject()

    for k, v in props do
        o[k] <- v

    o

let jarr (items: JsonNode seq) : JsonArray = JsonArray(Seq.toArray items)

let clone (n: JsonNode) : JsonNode =
    match n with
    | null -> null
    | n -> n.DeepClone()

/// A copy of object `a` with the properties of object `b` added.
let merge (a: JsonNode) (b: JsonNode) : JsonNode =
    let o = a.DeepClone().AsObject()

    for KeyValue(k, v) in b.AsObject() do
        o[k] <- clone v

    o

let toCompact (n: JsonNode) =
    match n with
    | null -> "null"
    | n -> n.ToJsonString(compact)

let toIndented (n: JsonNode) =
    match n with
    | null -> "null"
    | n -> n.ToJsonString(indented)

let tryProp (key: string) (n: JsonNode) : JsonNode option =
    match n with
    | :? JsonObject as o -> if o.ContainsKey key then Option.ofObj o[key] else None
    | _ -> None

let getStr (n: JsonNode) = n.GetValue<string>()

let getFloat (n: JsonNode) = n.GetValue<float>()

let getStrs (n: JsonNode) =
    n.AsArray() |> Seq.map getStr |> List.ofSeq

let isKind (kind: JsonValueKind) (n: JsonNode) =
    not (isNull n) && n.GetValueKind() = kind

let props (n: JsonNode) : KeyValuePair<string, JsonNode> seq = n.AsObject() :> _
