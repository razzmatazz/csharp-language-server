module CSharpLanguageServer.Tests.CodeLensTests

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let testCodeLensIsOnEachDeclaration () =
    use client = rentFixture "genericProject"
    use file = client.Open "Project/ClassAndInterfaceHierarchy.cs"

    let codeLensParams: CodeLensParams =
        { TextDocument = { Uri = file.Uri }
          WorkDoneToken = None
          PartialResultToken = None }

    let lenses: CodeLens[] option =
        client.Request("textDocument/codeLens", codeLensParams)

    Assert.That(lenses.IsSome, Is.True, "expected code lenses")

    let lensStarts =
        lenses.Value |> Array.map (fun l -> l.Range.Start.Line, l.Range.Start.Character)

    // `interface IGreetable`, `string GetGreeting();`, `class Person`, `public string Name`
    // and `public Person(string name)`: a lens on each declaration's name
    for start in [ (4u, 10u); (6u, 11u); (9u, 6u); (11u, 18u); (13u, 11u) ] do
        Assert.That(lensStarts, Does.Contain start, sprintf "expected a lens at %A" start)

    Assert.That(
        lenses.Value |> Array.forall (fun l -> l.Command.IsNone),
        Is.True,
        "expected lenses unresolved: their reference counts come from codeLens/resolve"
    )

[<Test>]
let testCodeLensResolveCountsReferences () =
    use client = rentFixture "genericProject"
    use file = client.Open "Project/ClassAndInterfaceHierarchy.cs"

    let codeLensParams: CodeLensParams =
        { TextDocument = { Uri = file.Uri }
          WorkDoneToken = None
          PartialResultToken = None }

    let lenses: CodeLens[] option =
        client.Request("textDocument/codeLens", codeLensParams)

    // the lens on `class Person`, which `class Student : Person` references
    let personLens =
        lenses
        |> Option.defaultValue [||]
        |> Array.find (fun l -> l.Range.Start.Line = 9u && l.Range.Start.Character = 6u)

    let resolved: CodeLens option = client.Request("codeLens/resolve", personLens)

    Assert.That(resolved.IsSome, Is.True, "expected codeLens/resolve to answer")

    match resolved.Value.Command with
    | Some command ->
        Assert.That(command.Command, Is.EqualTo("textDocument/references"))
        Assert.That(command.Title, Does.Match(@"^[1-9]\d* Reference\(s\)$"))
    | None -> Assert.Fail("expected a resolved lens to carry a command")
