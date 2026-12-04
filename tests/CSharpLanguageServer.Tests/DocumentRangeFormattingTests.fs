module CSharpLanguageServer.Tests.DocumentRangeFormattingTests

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let ``range formatting advertises ranges support when the client supports it`` () =
    let profile =
        { defaultClientProfile with
            ClientCapabilities =
                { defaultClientCapabilities with
                    TextDocument =
                        Some
                            { defaultClientCapabilities.TextDocument.Value with
                                RangeFormatting =
                                    Some
                                        { DynamicRegistration = None
                                          RangesSupport = Some true } } } }

    use client = rentFixtureWithProfile "genericProject" "rangesSupport" profile

    Assert.That(
        client.ServerCapabilities.Value.DocumentRangeFormattingProvider,
        Is.EqualTo(
            { WorkDoneProgress = None
              RangesSupport = Some true }
            |> U2<bool, DocumentRangeFormattingOptions>.C2
            |> Some
        )
    )

[<Test>]
let ``textDocument/rangesFormatting formats only the given ranges`` () =
    use client = rentFixture "genericProject"

    use classFile =
        client.OpenWithText(
            "Project/Class.cs",
            """class Class
{
    void M()
    {
        int a=1;
        int b=2;
        int c=3;
    }
}
"""
        )

    let textEdits: TextEdit[] option =
        client.Request(
            "textDocument/rangesFormatting",
            { TextDocument = { Uri = classFile.Uri }
              Ranges =
                [| { Start = { Line = 4u; Character = 0u }
                     End = { Line = 4u; Character = 16u } }
                   { Start = { Line = 6u; Character = 0u }
                     End = { Line = 6u; Character = 16u } } |]
              Options =
                { TabSize = 4u
                  InsertSpaces = true
                  TrimTrailingWhitespace = None
                  InsertFinalNewline = None
                  TrimFinalNewlines = None }
              WorkDoneToken = None }
        )

    let expected =
        """class Class
{
    void M()
    {
        int a = 1;
        int b=2;
        int c = 3;
    }
}
"""

    Assert.That(classFile.GetFileContentsWithTextEditsApplied(textEdits.Value), Is.EqualTo(expected))
