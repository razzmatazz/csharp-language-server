module CSharpLanguageServer.Roslyn.Conversions

open System
open System.IO

open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Text
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Util

module Position =
    let fromLinePosition (pos: LinePosition) : Position =
        { Line = uint32 pos.Line
          Character = uint32 pos.Character }

    let toLinePosition (lines: TextLineCollection) (pos: Position) : LinePosition =
        if int pos.Line >= lines.Count then
            LinePosition(lines.Count - 1, lines[lines.Count - 1].EndIncludingLineBreak - lines[lines.Count - 1].Start)
        else
            LinePosition(int pos.Line, int pos.Character)

    let toRoslynPosition (lines: TextLineCollection) =
        toLinePosition lines >> lines.GetPosition

module Range =
    let toLinePositionSpan (lines: TextLineCollection) (range: Range) : LinePositionSpan =
        LinePositionSpan(Position.toLinePosition lines range.Start, Position.toLinePosition lines range.End)

    let fromLinePositionSpan (pos: LinePositionSpan) : Range =
        { Start = Position.fromLinePosition pos.Start
          End = Position.fromLinePosition pos.End }

    let toTextSpan (lines: TextLineCollection) =
        toLinePositionSpan lines >> lines.GetTextSpan

    let fromTextSpan (lines: TextLineCollection) =
        lines.GetLinePositionSpan >> fromLinePositionSpan

module Location =
    let fromRoslynLocation (pathToUri: string -> string) (loc: Microsoft.CodeAnalysis.Location) : option<Location> =
        let toLspLocation (path: string) span : Location =
            { Uri = path |> pathToUri
              Range = span |> Range.fromLinePositionSpan }

        match loc.Kind with
        | LocationKind.SourceFile ->
            let mappedSourceLocation =
                loc.GetMappedLineSpan()
                |> Some
                |> Option.bind (fun mappedLoc ->
                    if mappedLoc.IsValid && File.Exists mappedLoc.Path then
                        Some mappedLoc
                    else
                        None)
                |> Option.map (fun mappedLoc -> toLspLocation mappedLoc.Path mappedLoc.Span)

            let sourceLocation =
                loc.SourceTree
                |> Option.ofObj
                |> Option.map _.FilePath
                |> Option.bind (fun filePath -> if File.Exists filePath then Some filePath else None)
                |> Option.map (fun filePath -> toLspLocation filePath (loc.GetLineSpan().Span))

            mappedSourceLocation |> Option.orElse sourceLocation

        | _ -> None

    /// Build an LSP Location for a symbol inside a source-generated document.
    /// `encodeUri` turns (projectFilePath, hintName) into the virtual csharp:/../generated/hint URI.
    let fromSourceGeneratedDocument
        (encodeUri: string -> string -> string)
        (doc: Microsoft.CodeAnalysis.SourceGeneratedDocument)
        (span: LinePositionSpan)
        : Location =
        { Uri = encodeUri doc.Project.FilePath doc.HintName
          Range = Range.fromLinePositionSpan span }

module TextEdit =
    let fromTextChange (lines: TextLineCollection) (changes: TextChange) : TextEdit =
        { Range = changes.Span |> Range.fromTextSpan lines
          NewText = changes.NewText }

module SymbolKind =
    let fromSymbol (symbol: ISymbol) : SymbolKind =
        match symbol with
        | :? ILocalSymbol -> SymbolKind.Variable
        | :? IFieldSymbol as fs ->
            if
                not (isNull fs.ContainingType)
                && fs.ContainingType.TypeKind = TypeKind.Enum
                && fs.HasConstantValue
            then
                SymbolKind.EnumMember
            else
                SymbolKind.Field
        | :? IPropertySymbol -> SymbolKind.Property
        | :? IMethodSymbol as ms ->
            match ms.MethodKind with
            | MethodKind.Constructor -> SymbolKind.Constructor
            | MethodKind.StaticConstructor -> SymbolKind.Constructor
            | MethodKind.BuiltinOperator -> SymbolKind.Operator
            | MethodKind.UserDefinedOperator -> SymbolKind.Operator
            | MethodKind.Conversion -> SymbolKind.Operator
            | _ -> SymbolKind.Method
        | :? ITypeSymbol as ts ->
            match ts.TypeKind with
            | TypeKind.Class -> SymbolKind.Class
            | TypeKind.Enum -> SymbolKind.Enum
            | TypeKind.Struct -> SymbolKind.Struct
            | TypeKind.Interface -> SymbolKind.Interface
            | TypeKind.Delegate -> SymbolKind.Class
            | TypeKind.Array -> SymbolKind.Array
            | TypeKind.TypeParameter -> SymbolKind.TypeParameter
            | _ -> SymbolKind.Class
        | :? IEventSymbol -> SymbolKind.Event
        | :? INamespaceSymbol -> SymbolKind.Namespace
        | _ -> SymbolKind.File

module SymbolName =
    let fromSymbol (format: SymbolDisplayFormat) (symbol: ISymbol) : string = symbol.ToDisplayString format

module CallHierarchyItem =
    let private displayStyle =
        SymbolDisplayFormat(
            typeQualificationStyle = SymbolDisplayTypeQualificationStyle.NameOnly,
            genericsOptions = SymbolDisplayGenericsOptions.IncludeTypeParameters,
            memberOptions =
                (SymbolDisplayMemberOptions.IncludeParameters
                 ||| SymbolDisplayMemberOptions.IncludeExplicitInterface),
            parameterOptions =
                (SymbolDisplayParameterOptions.IncludeParamsRefOut
                 ||| SymbolDisplayParameterOptions.IncludeExtensionThis
                 ||| SymbolDisplayParameterOptions.IncludeType),
            miscellaneousOptions = SymbolDisplayMiscellaneousOptions.UseSpecialTypes
        )

    let fromSymbolAndLocation (symbol: ISymbol) (location: Location) : CallHierarchyItem =
        let kind = SymbolKind.fromSymbol symbol
        let containingType = (symbol.ContainingType :> ISymbol) |> Option.ofObj
        let containingNamespace = (symbol.ContainingNamespace :> ISymbol) |> Option.ofObj

        { Name = symbol.ToDisplayString displayStyle
          Kind = kind
          Tags = None
          Detail =
            containingType
            |> Option.orElse containingNamespace
            |> Option.map (fun sym -> sym.ToDisplayString())
          Uri = location.Uri
          Range = location.Range
          SelectionRange = location.Range
          Data = None }

module TypeHierarchyItem =
    let private displayStyle =
        SymbolDisplayFormat(
            typeQualificationStyle = SymbolDisplayTypeQualificationStyle.NameOnly,
            genericsOptions = SymbolDisplayGenericsOptions.IncludeTypeParameters,
            memberOptions =
                (SymbolDisplayMemberOptions.IncludeParameters
                 ||| SymbolDisplayMemberOptions.IncludeExplicitInterface),
            parameterOptions =
                (SymbolDisplayParameterOptions.IncludeParamsRefOut
                 ||| SymbolDisplayParameterOptions.IncludeExtensionThis
                 ||| SymbolDisplayParameterOptions.IncludeType),
            miscellaneousOptions = SymbolDisplayMiscellaneousOptions.UseSpecialTypes
        )

    let fromSymbolAndLocation (symbol: ISymbol) (location: Location) : TypeHierarchyItem =
        let kind = SymbolKind.fromSymbol symbol
        let containingType = (symbol.ContainingType :> ISymbol) |> Option.ofObj
        let containingNamespace = (symbol.ContainingNamespace :> ISymbol) |> Option.ofObj

        { Name = symbol.ToDisplayString displayStyle
          Kind = kind
          Tags = None
          Detail =
            containingType
            |> Option.orElse containingNamespace
            |> Option.map (fun sym -> sym.ToDisplayString())
          Uri = location.Uri
          Range = location.Range
          SelectionRange = location.Range
          Data = None }

module SymbolInformation =
    let fromSymbol
        (pathToUri: string -> string)
        (format: SymbolDisplayFormat)
        (symbol: ISymbol)
        : SymbolInformation list =
        let toSymbolInformation loc =
            { Name = SymbolName.fromSymbol format symbol
              Kind = SymbolKind.fromSymbol symbol
              Location = loc
              ContainerName = None
              Deprecated = None
              Tags = None }

        symbol.Locations
        |> Seq.choose (Location.fromRoslynLocation pathToUri)
        |> Seq.map toSymbolInformation
        |> Seq.toList

module CompletionItemKind =
    let fromRoslynTag (tag: string) : CompletionItemKind =
        match tag with
        | "Class" -> CompletionItemKind.Class
        | "Delegate" -> CompletionItemKind.Function
        | "Enum" -> CompletionItemKind.Enum
        | "EnumMember" -> CompletionItemKind.EnumMember
        | "Interface" -> CompletionItemKind.Interface
        | "Structure" -> CompletionItemKind.Struct
        | "Local" -> CompletionItemKind.Variable
        | "Parameter" -> CompletionItemKind.Variable
        | "RangeVariable" -> CompletionItemKind.Variable
        | "Constant" -> CompletionItemKind.Constant
        | "Event" -> CompletionItemKind.Event
        | "Field" -> CompletionItemKind.Field
        | "Method" -> CompletionItemKind.Method
        | "Property" -> CompletionItemKind.Property
        | "Label" -> CompletionItemKind.Unit
        | "Keyword" -> CompletionItemKind.Keyword
        | "Namespace" -> CompletionItemKind.Module
        | "ExtensionMethod" -> CompletionItemKind.Method
        | "Assembly" -> CompletionItemKind.Module
        | "TypeParameter" -> CompletionItemKind.TypeParameter
        | _ -> CompletionItemKind.Property

module CompletionContext =
    let toRoslynCompletionTrigger
        (context: CompletionContext option)
        : Microsoft.CodeAnalysis.Completion.CompletionTrigger =
        context
        |> Option.bind (fun ctx ->
            match ctx.TriggerKind with
            | CompletionTriggerKind.Invoked
            | CompletionTriggerKind.TriggerForIncompleteCompletions ->
                Some Microsoft.CodeAnalysis.Completion.CompletionTrigger.Invoke
            | CompletionTriggerKind.TriggerCharacter ->
                ctx.TriggerCharacter
                |> Option.map Seq.head
                |> Option.map Microsoft.CodeAnalysis.Completion.CompletionTrigger.CreateInsertionTrigger
            | _ -> None)
        |> Option.defaultValue Microsoft.CodeAnalysis.Completion.CompletionTrigger.Invoke

module DiagnosticSeverity =
    let fromRoslynDiagnosticSeverity (sev: Microsoft.CodeAnalysis.DiagnosticSeverity) : DiagnosticSeverity =
        match sev with
        | Microsoft.CodeAnalysis.DiagnosticSeverity.Info -> DiagnosticSeverity.Information
        | Microsoft.CodeAnalysis.DiagnosticSeverity.Warning -> DiagnosticSeverity.Warning
        | Microsoft.CodeAnalysis.DiagnosticSeverity.Error -> DiagnosticSeverity.Error
        | Microsoft.CodeAnalysis.DiagnosticSeverity.Hidden -> DiagnosticSeverity.Hint
        | _ -> DiagnosticSeverity.Warning

module Diagnostic =
    let fromRoslynDiagnostic
        (pathToUri: string -> string)
        (diagnostic: Microsoft.CodeAnalysis.Diagnostic)
        : Diagnostic * string =
        let diagnosticCodeUrl = diagnostic.Descriptor.HelpLinkUri |> Option.ofObj

        let mappedLineSpan = diagnostic.Location.GetMappedLineSpan()

        let diagnostic =
            { Range = mappedLineSpan.Span |> Range.fromLinePositionSpan
              Severity = Some(diagnostic.Severity |> DiagnosticSeverity.fromRoslynDiagnosticSeverity)
              Code = Some(U2.C2 diagnostic.Id)
              CodeDescription = diagnosticCodeUrl |> Option.map (fun x -> { Href = x |> URI })
              Source = Some "lsp"
              Message = U2.C1(diagnostic.GetMessage())
              RelatedInformation = None
              // TODO: Convert diagnostic.Descriptor.CustomTags to Tags
              Tags = None
              Data = None }

        (diagnostic, mappedLineSpan.Path |> pathToUri)
