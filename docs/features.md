# Decompiled and Source-Generated Document URIs

When the `metadataUris` feature is enabled, `textDocument/definition` on a
symbol that lives outside the user's own source files returns a virtual
`csharp:/` URI instead of a temporary file path. There are two kinds:

| Kind | URI format |
|------|-----------|
| Decompiled assembly symbol | `csharp:/<project.csproj>/decompiled/<Symbol>.cs` |
| Source-generated file | `csharp:/<project.csproj>/generated/<HintName>` |

Clients fetch the source text for such a URI with LSP 3.18's
`workspace/textDocumentContent` request, or with the custom `csharp/metadata`
request for clients without 3.18 support.

## Enabling the feature

Any one of the following is sufficient:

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

This only serves `csharp:/` URIs: the server still returns them only when the
`metadataUris` feature is enabled (see above).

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
