module CSharpLanguageServer.Tests.SignatureHelpTests

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let ``test textDocument/signatureHelp works`` () =
    use client = rentFixture "genericProject"
    use classFile = client.Open "Project/Class.cs"

    let signatureHelpParams0: SignatureHelpParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 12u; Character = 16u }
          WorkDoneToken = None
          Context = None }

    let signatureHelp0: SignatureHelp option =
        client.Request("textDocument/signatureHelp", signatureHelpParams0)

    match signatureHelp0 with
    | None -> failwith "Some SignatureHelp was expected"
    | Some sh ->
        Assert.That(sh.Signatures.Length, Is.EqualTo(1))

        let expectedSignature0 =
            { Label = "void Class.MethodA(string arg)"
              Documentation =
                Some(
                    U2.C2
                        { Kind = MarkupKind.Markdown
                          Value = "" }
                )
              Parameters =
                Some
                    [| { Label = U2.C1 "string arg"
                         Documentation = None } |]
              ActiveParameter = None }

        Assert.That(sh.Signatures[0], Is.EqualTo(expectedSignature0))

        Assert.That(sh.ActiveSignature, Is.EqualTo(Some 0u))
        Assert.That(sh.ActiveParameter, Is.EqualTo(Some(Some 0u)))

let private activeParameterSource =
    """class Class
{
    void Two(int a, string b) { }
    void Many(params int[] xs) { }
    void M()
    {
        Two(1, "x");
        Two(1, "x", 3);
        Many(1, 2, 3);
    }
}
"""

[<Test>]
let ``signatureHelp activeParameter is the last parameter when the cursor is on the last argument`` () =
    use client = rentFixture "genericProject"
    use classFile = client.OpenWithText("Project/Class.cs", activeParameterSource)

    // `Two(1, "x");`: on `x`
    let signatureHelp: SignatureHelp option =
        client.Request(
            "textDocument/signatureHelp",
            { TextDocument = { Uri = classFile.Uri }
              Position = { Line = 6u; Character = 16u }
              WorkDoneToken = None
              Context = None }
        )

    Assert.That(signatureHelp.Value.ActiveParameter, Is.EqualTo(Some(Some 1u)))

[<Test>]
let ``signatureHelp activeParameter stays on a params parameter for extra arguments`` () =
    use client = rentFixture "genericProject"
    use classFile = client.OpenWithText("Project/Class.cs", activeParameterSource)

    // `Many(1, 2, 3);`: on `3`
    let signatureHelp: SignatureHelp option =
        client.Request(
            "textDocument/signatureHelp",
            { TextDocument = { Uri = classFile.Uri }
              Position = { Line = 8u; Character = 19u }
              WorkDoneToken = None
              Context = None }
        )

    Assert.That(signatureHelp.Value.ActiveParameter, Is.EqualTo(Some(Some 0u)))

[<Test>]
let ``signatureHelp activeParameter is omitted past the last parameter`` () =
    use client = rentFixture "genericProject"
    use classFile = client.OpenWithText("Project/Class.cs", activeParameterSource)

    // `Two(1, "x", 3);`: on `3`
    let signatureHelp: SignatureHelp option =
        client.Request(
            "textDocument/signatureHelp",
            { TextDocument = { Uri = classFile.Uri }
              Position = { Line = 7u; Character = 20u }
              WorkDoneToken = None
              Context = None }
        )

    Assert.That(signatureHelp.Value.ActiveParameter, Is.EqualTo(None))

[<Test>]
let ``signatureHelp activeParameter is null past the last parameter when the client supports it`` () =
    let signatureHelpCapability: SignatureHelpClientCapabilities =
        { DynamicRegistration = None
          SignatureInformation =
            Some
                { DocumentationFormat = None
                  ParameterInformation = None
                  ActiveParameterSupport = None
                  NoActiveParameterSupport = Some true }
          ContextSupport = None }

    let profile =
        { defaultClientProfile with
            ClientCapabilities =
                { defaultClientCapabilities with
                    TextDocument =
                        Some
                            { defaultClientCapabilities.TextDocument.Value with
                                SignatureHelp = Some signatureHelpCapability } } }

    use client =
        rentFixtureWithProfile "genericProject" "noActiveParameterSupport" profile

    use classFile = client.OpenWithText("Project/Class.cs", activeParameterSource)

    // `Two(1, "x", 3);`: on `3`
    let signatureHelp: SignatureHelp option =
        client.Request(
            "textDocument/signatureHelp",
            { TextDocument = { Uri = classFile.Uri }
              Position = { Line = 7u; Character = 20u }
              WorkDoneToken = None
              Context = None }
        )

    Assert.That(signatureHelp.Value.ActiveParameter, Is.EqualTo(Some(None: uint32 option)))
