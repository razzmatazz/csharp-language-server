module CSharpLanguageServer.Tests.IonideLanguageServerProtocolTests

open System.Text.Json

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server

// `key: T | null` in the LSP meta model: required, so None must be sent as an explicit null.

[<Test>]
let ``a document identifier with no version is sent with version null`` () =
    let identifier: OptionalVersionedTextDocumentIdentifier =
        { Uri = "file:///Class.cs"
          Version = None }

    let json = (serialize identifier).JsonElement

    Assert.That(json.GetProperty("version").ValueKind, Is.EqualTo(JsonValueKind.Null))

[<Test>]
let ``a workspace diagnostic report with no version is sent with version null`` () =
    let report: WorkspaceFullDocumentDiagnosticReport =
        { Kind = "full"
          ResultId = None
          Items = [||]
          Uri = "file:///Class.cs"
          Version = None }

    let json = (serialize report).JsonElement

    Assert.That(json.GetProperty("version").ValueKind, Is.EqualTo(JsonValueKind.Null))
