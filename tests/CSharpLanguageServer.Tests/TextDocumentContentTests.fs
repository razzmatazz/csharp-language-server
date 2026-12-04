module CSharpLanguageServer.Tests.TextDocumentContentTests

open System

open NUnit.Framework
open Ionide.LanguageServerProtocol.Types
open Ionide.LanguageServerProtocol.Server

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let ``workspace/textDocumentContent is advertised for csharp scheme when the client supports it`` () =
    let profile =
        { defaultClientProfile with
            ClientCapabilities =
                { defaultClientCapabilities with
                    Workspace =
                        Some
                            { defaultClientCapabilities.Workspace.Value with
                                TextDocumentContent = Some { DynamicRegistration = None } } } }

    use client = rentFixtureWithProfile "genericProject" "textDocumentContent" profile

    Assert.That(
        client.ServerCapabilities.Value.Workspace.Value.TextDocumentContent,
        Is.EqualTo(
            { TextDocumentContentOptions.Schemes = [| "csharp" |] }
            |> U2<TextDocumentContentOptions, TextDocumentContentRegistrationOptions>.C1
            |> Some
        )
    )

[<Test>]
let ``workspace/textDocumentContent is registered dynamically when the client asks for it`` () =
    let profile =
        { defaultClientProfile with
            ClientCapabilities =
                { defaultClientCapabilities with
                    Workspace =
                        Some
                            { defaultClientCapabilities.Workspace.Value with
                                TextDocumentContent = Some { DynamicRegistration = Some true } } } }

    // Not rented: pooled leases can't see the RPC log from `initialized`, where the
    // registration is sent.
    use client = activateFixtureExt "genericProject" profile emptyFixturePatch id

    let serverCaps = client.GetState().ServerCapabilities.Value
    Assert.That(serverCaps.Workspace.Value.TextDocumentContent, Is.EqualTo(None))

    waitUntilOrTimeout
        (TimeSpan.FromSeconds 5.0)
        (fun () -> client.ServerDidInvoke "client/registerCapability")
        "server never sent client/registerCapability after initialized"

    let registrationParams =
        client.GetRpcLog()
        |> Seq.find (fun message ->
            message.Source = Server
            && (Some message.Message |> jeStringProp "method") = Some "client/registerCapability")
        |> _.Message
        |> Some
        |> indexJE "params"
        |> Option.get
        |> LSPAny.fromJsonElement
        |> deserialize<RegistrationParams>

    let registerOptions =
        registrationParams.Registrations
        |> Array.find (fun registration -> registration.Method = "workspace/textDocumentContent")
        |> _.RegisterOptions.Value
        |> deserialize<TextDocumentContentRegistrationOptions>

    Assert.That(registerOptions.Schemes, Is.EqualTo(box [| "csharp" |]))

[<Test>]
let ``workspace/textDocumentContent returns decompiled source for a csharp:/ uri`` () =
    use client = rentFixture "genericProject"

    let csharpUriForSystemString =
        client.SolutionDir
        |> Uri
        |> string
        |> _.Substring("file:///".Length)
        |> sprintf "csharp:/%s/Project/Project.csproj/decompiled/System.String.cs"

    let content: TextDocumentContentResult =
        client.Request("workspace/textDocumentContent", { Uri = csharpUriForSystemString })

    Assert.That(content.Text, Does.StartWith "using System")
    Assert.That(content.Text, Does.Contain "public sealed class String")

[<Test>]
let ``workspace/textDocumentContent fails for a csharp:/ uri with no content`` () =
    use client = rentFixture "genericProject"

    let csharpUriForMissingType =
        client.SolutionDir
        |> Uri
        |> string
        |> _.Substring("file:///".Length)
        |> sprintf "csharp:/%s/Project/Project.csproj/decompiled/No.Such.Type.cs"

    let ex =
        Assert.Throws<Exception>(
            Action(fun () ->
                client.Request<TextDocumentContentParams, TextDocumentContentResult>(
                    "workspace/textDocumentContent",
                    { Uri = csharpUriForMissingType }
                )
                |> ignore)
        )

    Assert.That((ex |> nonNull "ex").Message, Does.Contain "no content for")
