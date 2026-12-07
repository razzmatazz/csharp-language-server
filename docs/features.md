# Decompiled and Source-Generated Document URIs

When the `metadataUris` feature is enabled, `textDocument/definition` on a
symbol that lives outside the user's own source files returns a virtual
`csharp:/` URI. Without it, a symbol from an assembly has no location, and
source-generated code is returned under the generator's file path, which usually
doesn't exist on disk. There are two kinds:

| Kind | URI format |
|------|-----------|
| Decompiled assembly symbol | `csharp:/<project.csproj>/decompiled/<Symbol>.cs` |
| Source-generated file | `csharp:/<project.csproj>/generated/<HintName>` |

Clients fetch the source text for such a URI with LSP 3.18's
`workspace/textDocumentContent` request, or with the custom `csharp/metadata`
request for clients without 3.18 support.

These documents are read-only, but navigation works inside them: definition,
hover, references and the other features that never edit a document. For clients
that use dynamic registration, those features are registered for the `csharp`
scheme too. A `didOpen` for a document the server hasn't decompiled yet, such as
one still open in the editor after a server restart, decompiles it again; a
`csharp:/` document is never added to the solution as a file.

## Enabling the feature

The feature is on by default for clients that send the LSP 3.18
`workspace.textDocumentContent` client capability, unless it is set explicitly:
`csharp.useMetadataUris = false` turns it off. For other clients, any one of the
following is sufficient:

- Set `csharp.useMetadataUris = true` in your editor's workspace configuration
  (`workspace/configuration` / `workspace/didChangeConfiguration`)
- Pass `--features metadata-uris` on the command line
- Set the `experimental.csharp.metadataUris` client capability to `true` during
  LSP initialization

## `workspace/textDocumentContent` request (LSP 3.18)

When the client sends the `workspace.textDocumentContent` client capability, the
server advertises `workspace.textDocumentContent = { "schemes": ["csharp"] }`
(or registers it dynamically if the client asks for that). The request takes
`{ "uri": "csharp:/..." }` and returns `{ "text": "..." }`. A URI with no
content fails with an `InvalidParams` error. Clients should treat the document
as read-only.

This only serves `csharp:/` URIs. The server returns them by default to clients
that send this capability, unless `metadataUris` is turned off (see above).

## `csharp/metadata` request

### Request

```json
{
  "textDocument": {
    "uri": "csharp:/<project.csproj>/decompiled/System.String.cs"
  }
}
```

The `uri` must be a `csharp:/` URI obtained from a prior `textDocument/definition`
(or similar) response. Both decompiled and source-generated URIs are accepted.

### Response

```json
{
  "projectName": "MyProject",
  "assemblyName": "System.Runtime",
  "symbolName": "System.String",
  "source": "using System.Buffers;\n..."
}
```

| Field | Description |
|-------|-------------|
| `projectName` | Name of the Roslyn project that owns the document |
| `assemblyName` | Assembly name (decompiled: containing assembly; generated: project assembly) |
| `symbolName` | Fully-qualified type name (decompiled) or hint name (source-generated) |
| `source` | Full source text of the decompiled or generated document |

## Editor integration

### Neovim

```lua
local params = { textDocument = { uri = uri } }
local result, err = client.request_sync("csharp/metadata", params, 10000)
if not err then
  local source = result.result.source
end
```

A ready-made plugin is available:
[csharpls-extended-lsp.nvim](https://github.com/Decodetalkers/csharpls-extended-lsp.nvim)

### Visual Studio Code

[vscode-csharp-ls](https://github.com/vytautassurvila/vscode-csharp-ls)
