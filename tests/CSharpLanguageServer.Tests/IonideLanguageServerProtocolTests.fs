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

// `key?: T | null`: optional and nullable, so None, Some None and Some (Some v) are all distinct.

[<Test>]
let ``an optional nullable property is omitted when None`` () =
    let signatureHelp: SignatureHelp =
        { Signatures = [||]
          ActiveSignature = None
          ActiveParameter = None }

    let json = (serialize signatureHelp).JsonElement

    Assert.That(fst (json.TryGetProperty("activeParameter")), Is.False)
    Assert.That(deserialize<SignatureHelp>(serialize signatureHelp).ActiveParameter, Is.EqualTo(None))

[<Test>]
let ``an optional nullable property is sent as null when Some None`` () =
    let signatureHelp: SignatureHelp =
        { Signatures = [||]
          ActiveSignature = None
          ActiveParameter = Some None }

    let json = (serialize signatureHelp).JsonElement

    Assert.That(json.GetProperty("activeParameter").ValueKind, Is.EqualTo(JsonValueKind.Null))

    Assert.That(
        deserialize<SignatureHelp>(serialize signatureHelp).ActiveParameter,
        Is.EqualTo(Some(None: uint32 option))
    )

[<Test>]
let ``an optional nullable property is sent as its value when Some (Some v)`` () =
    let signatureHelp: SignatureHelp =
        { Signatures = [||]
          ActiveSignature = None
          ActiveParameter = Some(Some 1u) }

    let json = (serialize signatureHelp).JsonElement

    Assert.That(json.GetProperty("activeParameter").GetUInt32(), Is.EqualTo(1u))
    Assert.That(deserialize<SignatureHelp>(serialize signatureHelp).ActiveParameter, Is.EqualTo(Some(Some 1u)))
