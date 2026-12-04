module CSharpLanguageServer.Tests.SelectionRangeTests

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

type private R = (uint32 * uint32) * (uint32 * uint32)

let private selectionRangesAt
    (client: PooledLspTestClient)
    (doc: PooledLspDocumentHandle)
    (positions: (uint32 * uint32) list)
    : SelectionRange array option =
    let selectionRangeParams: SelectionRangeParams =
        { TextDocument = { Uri = doc.Uri }
          Positions =
            positions
            |> List.map (fun (line, character) -> { Line = line; Character = character })
            |> Array.ofList
          WorkDoneToken = None
          PartialResultToken = None }

    client.Request("textDocument/selectionRange", selectionRangeParams)

/// The ranges of a selection range and its parents, innermost first.
let rec private chainOf (sr: SelectionRange) : R list =
    let r =
        (sr.Range.Start.Line, sr.Range.Start.Character), (sr.Range.End.Line, sr.Range.End.Character)

    r :: (sr.Parent |> Option.map chainOf |> Option.defaultValue [])

let private chainAt client doc position : R list =
    match selectionRangesAt client doc [ position ] with
    | Some [| sr |] -> chainOf sr
    | other -> failwithf "Expected one selection range at %A, got: %A" position other

let private contains (outer: R) (inner: R) =
    let (os, oe), (is', ie) = outer, inner
    os <= is' && ie <= oe

/// `expected` appears in `chain` in this order, possibly with other ranges between.
let private assertExpandsThrough (expected: R list) (chain: R list) =
    let rec isSubsequence expected chain =
        match expected, chain with
        | [], _ -> true
        | _, [] -> false
        | e :: es, c :: cs when e = c -> isSubsequence es cs
        | _, _ :: cs -> isSubsequence expected cs

    Assert.That(
        isSubsequence expected chain,
        Is.True,
        sprintf "Expected selection to expand through %A, got: %A" expected chain
    )

let private assertStrictlyNested (chain: R list) =
    for inner, outer in chain |> List.pairwise do
        Assert.That(
            contains outer inner && outer <> inner,
            Is.True,
            sprintf "Expected %A to strictly contain %A in: %A" outer inner chain
        )

[<Test>]
let ``textDocument/selectionRange returns one selection range per position`` () =
    use client = rentFixture "genericProject"
    use doc = client.Open "Project/Class.cs"

    let result = selectionRangesAt client doc [ (6u, 15u); (7u, 16u); (12u, 8u) ]

    Assert.That(result |> Option.map Array.length, Is.EqualTo(Some 3))

[<Test>]
let ``textDocument/selectionRange expands from an identifier through its declaration to the class`` () =
    use client = rentFixture "genericProject"
    use doc = client.Open "Project/Class.cs"

    // `string str = "";` — cursor on `str`
    let chain = chainAt client doc (6u, 15u)

    Assert.That(chain |> List.head, Is.EqualTo(((6u, 15u), (6u, 18u)): R), "innermost range is the identifier")

    assertExpandsThrough
        [ (6u, 15u), (6u, 18u) // str
          (6u, 15u), (6u, 23u) // str = ""
          (6u, 8u), (6u, 23u) // string str = ""
          (6u, 8u), (6u, 24u) // string str = "";
          (5u, 4u), (8u, 5u) // { ... } method body
          (4u, 4u), (8u, 5u) // public void MethodA(...) { ... }
          (2u, 0u), (14u, 1u) ] // class Class { ... }
        chain

[<Test>]
let ``textDocument/selectionRange expands from a member name through the invocation`` () =
    use client = rentFixture "genericProject"
    use doc = client.Open "Project/Class.cs"

    // `Console.WriteLine(str);` — cursor on `WriteLine`
    let chain = chainAt client doc (7u, 16u)

    assertExpandsThrough
        [ (7u, 16u), (7u, 25u) // WriteLine
          (7u, 8u), (7u, 25u) // Console.WriteLine
          (7u, 8u), (7u, 30u) // Console.WriteLine(str)
          (7u, 8u), (7u, 31u) // Console.WriteLine(str);
          (5u, 4u), (8u, 5u) ] // method body
        chain

[<Test>]
let ``textDocument/selectionRange parents strictly contain their children`` () =
    use client = rentFixture "genericProject"
    use doc = client.Open "Project/Class.cs"

    for position in [ (6u, 15u); (7u, 16u); (12u, 8u); (4u, 24u) ] do
        chainAt client doc position |> assertStrictlyNested
