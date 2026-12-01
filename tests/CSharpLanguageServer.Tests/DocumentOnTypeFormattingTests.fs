module CSharpLanguageServer.Tests.DocumentOnTypeFormattingTests

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let ``textDocument/onTypeFormatting inserts the end tag after a start tag's > in .cshtml`` () =
    use client = rentFixture "razorProject"

    /// The edits after typing the `>` just before `|` in `text`
    let editsAfterTyping (text: string) =
        let line, character =
            let before = text.Substring(0, text.IndexOf '|')
            let lines = before.Split '\n'
            uint32 (lines.Length - 1), uint32 (Array.last lines).Length

        use cshtmlFile =
            client.OpenWithText("Project/Views/Home/HtmlMarkup.cshtml", text.Replace("|", ""))

        let onTypeFormattingParams: DocumentOnTypeFormattingParams =
            { TextDocument = { Uri = cshtmlFile.Uri }
              Position = { Line = line; Character = character }
              Ch = ">"
              Options =
                { TabSize = 4u
                  InsertSpaces = true
                  TrimTrailingWhitespace = None
                  InsertFinalNewline = None
                  TrimFinalNewlines = None } }

        let edits: TextEdit[] option =
            client.Request("textDocument/onTypeFormatting", onTypeFormattingParams)

        edits
        |> Option.map (Array.map (fun e -> e.Range.Start.Line, e.Range.Start.Character, e.NewText))

    Assert.That(editsAfterTyping "<div>\n    <section>|\n</div>", Is.EqualTo(Some [| (1u, 13u, "</section>") |]))
    Assert.That(editsAfterTyping "<p class=\"a\">|", Is.EqualTo(Some [| (0u, 13u, "</p>") |]))

    // void and self-closing elements, and elements already closed, get no end tag
    Assert.That(editsAfterTyping "<div><br>|</div>", Is.EqualTo None)
    Assert.That(editsAfterTyping "<div><span />|</div>", Is.EqualTo None)
    Assert.That(editsAfterTyping "<p>|text</p>", Is.EqualTo None)

    // `>` in C# is not a tag
    Assert.That(editsAfterTyping "@{ var b = 2 >| 1; }", Is.EqualTo None)
