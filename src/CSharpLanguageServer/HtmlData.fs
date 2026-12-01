/// HTML elements, attributes and attribute values with their descriptions, for completion
/// and hover in `.cshtml` markup.  The data is generated into `HtmlData.cg.fs`.
module CSharpLanguageServer.HtmlData.Lookup

open System

open CSharpLanguageServer.HtmlData.Generated

let private elementsByName = elements |> Array.map (fun e -> e.Name, e) |> dict

let private valueSetsByName = valueSets |> dict

/// The HTML element called `name` (case-insensitive), if HTML defines one.
let tryFindElement (name: string) : HtmlElement option =
    match elementsByName.TryGetValue(name.ToLowerInvariant()) with
    | true, element -> Some element
    | _ -> None

/// Whether `name` is a void element (`<br>`, `<input>`, ...), which has no end tag.
let isVoidElement (name: string) =
    tryFindElement name |> Option.exists _.IsVoid

/// The attributes an element called `name` takes: its own, then the global ones.
let attributesOf (name: string) : HtmlAttribute array =
    let own = tryFindElement name |> Option.map _.Attributes |> Option.defaultValue [||]
    Array.append own globalAttributes

/// The attribute `attributeName` (case-insensitive) on an element called `elementName`.
let tryFindAttribute (elementName: string) (attributeName: string) : HtmlAttribute option =
    attributesOf elementName
    |> Array.tryFind (fun a -> String.Equals(a.Name, attributeName, StringComparison.OrdinalIgnoreCase))

/// The values `attribute` can take, where HTML lists them.
let valuesOf (attribute: HtmlAttribute) : HtmlValue array =
    attribute.ValueSet
    |> Option.bind (fun name ->
        match valueSetsByName.TryGetValue name with
        | true, values -> Some values
        | _ -> None)
    |> Option.defaultValue [||]
