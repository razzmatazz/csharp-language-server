namespace CSharpLanguageServer.Roslyn.WorkspaceServices

open System
open System.Collections.Generic
open System.Reflection
open System.Threading.Tasks
open System.Collections.Immutable
open System.Composition
open System.Composition.Convention
open System.Composition.Hosting

open Castle.DynamicProxy
open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.Host
open Microsoft.CodeAnalysis.Host.Mef
open Microsoft.Extensions.Logging

open CSharpLanguageServer.Logging
open CSharpLanguageServer.Util


type CleanCodeGenerationOptionsProviderInterceptor(_logMessage) =
    interface IInterceptor with
        member __.Intercept(invocation: IInvocation) =
            match invocation.Method.Name with
            | "GetCleanCodeGenerationOptionsAsync" ->
                let workspacesAssembly = Assembly.Load "Microsoft.CodeAnalysis.Workspaces"

                let cleanCodeGenOptionsType =
                    workspacesAssembly.GetType "Microsoft.CodeAnalysis.CodeGeneration.CleanCodeGenerationOptions"
                    |> nonNull
                        "workspacesAssembly.GetType('Microsoft.CodeAnalysis.CodeGeneration.CleanCodeGenerationOptions')"

                let getDefaultMI =
                    cleanCodeGenOptionsType.GetMethod "GetDefault"
                    |> nonNull "cleanCodeGenOptionsType.GetMethod('GetDefault')"

                let argLanguageServices = invocation.Arguments[0]

                let defaultCleanCodeGenOptions =
                    getDefaultMI.Invoke(null, [| argLanguageServices |])

                let valueTaskType = typedefof<ValueTask<_>>

                let valueTaskTypeForCleanCodeGenOptions =
                    valueTaskType.MakeGenericType [| cleanCodeGenOptionsType |]

                invocation.ReturnValue <-
                    Activator.CreateInstance(valueTaskTypeForCleanCodeGenOptions, defaultCleanCodeGenOptions)

            | _ -> NotImplementedException(string invocation.Method) |> raise


type CleanCodeGenOptionsProxy(logMessage) =
    static let workspacesAssembly = Assembly.Load "Microsoft.CodeAnalysis.Workspaces"
    static let generator = ProxyGenerator()

    static let cleanCodeGenOptionsProvTypeMaybe =
        workspacesAssembly.GetType "Microsoft.CodeAnalysis.CodeGeneration.AbstractCleanCodeGenerationOptionsProvider"
        |> Option.ofObj


    member __.Create() =
        let interceptor = CleanCodeGenerationOptionsProviderInterceptor logMessage

        // Castle's ProxyGenerator/ModuleScope has known thread-safety hazards around
        // concurrent proxy type generation/instantiation (see castleproject/Core#390);
        // `lock` is re-entrant per-thread so nested interceptor calls on the same
        // thread won't self-deadlock the way a SemaphoreSlim(1,1) would.
        let proxyMaybe =
            cleanCodeGenOptionsProvTypeMaybe
            |> Option.map (fun cleanCodeGenOptionsProvType ->
                lock generator (fun () -> generator.CreateClassProxy(cleanCodeGenOptionsProvType, interceptor)))

        match proxyMaybe with
        | Some proxy -> proxy
        | None -> failwith "Could not create CleanCodeGenerationOptionsProvider proxy"


type LegacyWorkspaceOptionServiceInterceptor(logMessage) =
    interface IInterceptor with
        member __.Intercept(invocation: IInvocation) =
            //logMessage (sprintf "LegacyWorkspaceOptionServiceInterceptor: %s" (string invocation.Method))

            match invocation.Method.Name with
            | "RegisterWorkspace" -> ()
            | "GetGenerateEqualsAndGetHashCodeFromMembersGenerateOperators" -> invocation.ReturnValue <- box true
            | "GetGenerateEqualsAndGetHashCodeFromMembersImplementIEquatable" -> invocation.ReturnValue <- box true
            | "GetGenerateConstructorFromMembersOptionsAddNullChecks" -> invocation.ReturnValue <- box true
            | "get_GenerateOverrides" -> invocation.ReturnValue <- box true
            | "get_CleanCodeGenerationOptionsProvider" ->
                invocation.ReturnValue <- CleanCodeGenOptionsProxy(logMessage).Create()
            | _ -> NotImplementedException(string invocation.Method) |> raise


type PickMembersServiceInterceptor(_logMessage) =
    interface IInterceptor with
        member __.Intercept(invocation: IInvocation) =

            match invocation.Method.Name with
            | "PickMembers" ->
                let argMembers = invocation.Arguments[1]
                let argOptions = invocation.Arguments[2]

                let pickMembersResultType = invocation.Method.ReturnType

                invocation.ReturnValue <-
                    Activator.CreateInstance(pickMembersResultType, argMembers, argOptions, box true)

            | _ -> NotImplementedException(string invocation.Method) |> raise


type ExtractClassOptionsServiceInterceptor(_logMessage) =

    let getExtractClassOptionsImpl (argOriginalType: INamedTypeSymbol) : Object =
        let featuresAssembly = Assembly.Load "Microsoft.CodeAnalysis.Features"

        let typeName = "Base" + argOriginalType.Name
        let fileName = typeName + ".cs"
        let sameFile = box true

        let immArrayType = typeof<ImmutableArray>

        let extractClassMemberAnalysisResultType =
            featuresAssembly.GetType "Microsoft.CodeAnalysis.ExtractClass.ExtractClassMemberAnalysisResult"
            |> nonNull
                "featuresAssembly.GetType('Microsoft.CodeAnalysis.ExtractClass.ExtractClassMemberAnalysisResult')"

        let resultListType =
            typedefof<List<_>>.MakeGenericType extractClassMemberAnalysisResultType

        let resultList = Activator.CreateInstance resultListType

        let memberFilter (m: ISymbol) =
            match m with
            | :? IMethodSymbol as ms -> ms.MethodKind = MethodKind.Ordinary
            | :? IFieldSymbol as fs -> not fs.IsImplicitlyDeclared
            | _ -> m.Kind = SymbolKind.Property || m.Kind = SymbolKind.Event

        let selectedMembersToAdd = argOriginalType.GetMembers() |> Seq.filter memberFilter

        for memberToAdd in selectedMembersToAdd do
            let memberAnalysisResult =
                Activator.CreateInstance(extractClassMemberAnalysisResultType, memberToAdd, false)

            let resultListAddMI =
                resultListType.GetMethod "Add" |> nonNull "resultListType.GetMethod('Add')"

            resultListAddMI.Invoke(resultList, [| memberAnalysisResult |]) |> ignore

        let resultListToArrayMI =
            resultListType.GetMethod "ToArray"
            |> nonNull "resultListType.GetMethod('ToArray')"

        let resultListAsArray = resultListToArrayMI.Invoke(resultList, null)

        let immArrayCreateFromArrayMI =
            immArrayType.GetMethods()
            |> Seq.filter (fun m -> m.GetParameters().Length = 1 && (m.GetParameters()[0]).ParameterType.IsArray)
            |> Seq.head

        let emptyMemberAnalysisResults =
            immArrayCreateFromArrayMI
                .MakeGenericMethod([| extractClassMemberAnalysisResultType |])
                .Invoke(null, [| resultListAsArray |])
            |> nonNull "MakeGenericMethod()"

        let extractClassOptionsType =
            featuresAssembly.GetType "Microsoft.CodeAnalysis.ExtractClass.ExtractClassOptions"
            |> nonNull "featuresAssembly.GetType('Microsoft.CodeAnalysis.ExtractClass.ExtractClassOptions')"

        Activator.CreateInstance(extractClassOptionsType, fileName, typeName, sameFile, emptyMemberAnalysisResults)
        |> nonNull (sprintf "could not Activator.CreateInstance(%s,..)" (string extractClassOptionsType))

    interface IInterceptor with
        member __.Intercept(invocation: IInvocation) =

            match invocation.Method.Name with
            | "GetExtractClassOptionsAsync" ->
                let argOriginalType = invocation.Arguments[1] :?> INamedTypeSymbol
                let extractClassOptionsValue = getExtractClassOptionsImpl argOriginalType
                invocation.ReturnValue <- Task.fromResult (extractClassOptionsValue.GetType(), extractClassOptionsValue)

            | "GetExtractClassOptions" ->
                let argOriginalType = invocation.Arguments[1] :?> INamedTypeSymbol
                invocation.ReturnValue <- getExtractClassOptionsImpl argOriginalType

            | _ -> NotImplementedException(string invocation.Method) |> raise


type ExtractInterfaceOptionsServiceInterceptor(logMessage) =
    interface IInterceptor with

        member __.Intercept(invocation: IInvocation) =
            let argExtractableMembers, argDefaultInterfaceName =
                match
                    invocation.Method.Name, invocation.Arguments[1], invocation.Arguments[2], invocation.Arguments[3]
                with
                | "GetExtractInterfaceOptions",
                  (:? ImmutableArray<ISymbol> as extractableMembers),
                  (:? string as interfaceName),
                  _ -> extractableMembers, interfaceName
                | "GetExtractInterfaceOptions",
                  _,
                  (:? ImmutableArray<ISymbol> as extractableMembers),
                  (:? string as interfaceName) -> extractableMembers, interfaceName
                | "GetExtractInterfaceOptionsAsync",
                  _,
                  (:? List<ISymbol> as extractableMembers),
                  (:? string as interfaceName) -> extractableMembers.ToImmutableArray(), interfaceName
                | _ -> NotImplementedException(string invocation.Method.Name) |> raise

            let fileName = sprintf "%s.cs" argDefaultInterfaceName

            let featuresAssembly = Assembly.Load "Microsoft.CodeAnalysis.Features"

            let extractInterfaceOptionsResultType =
                featuresAssembly.GetType "Microsoft.CodeAnalysis.ExtractInterface.ExtractInterfaceOptionsResult"
                |> nonNull
                    "featuresAssembly.GetType('Microsoft.CodeAnalysis.ExtractInterface.ExtractInterfaceOptionsResult')"

            let locationEnumType =
                extractInterfaceOptionsResultType.GetNestedType "ExtractLocation"
                |> nonNull "extractInterfaceOptionsResultType.GetNestedType('ExtractLocation')"

            let location =
                Enum.Parse(locationEnumType, "NewFile")
                |> fun v -> Convert.ChangeType(v, locationEnumType)

            invocation.ReturnValue <-
                match invocation.Method.Name with
                | "GetExtractInterfaceOptionsAsync" ->
                    Task.fromResult (
                        extractInterfaceOptionsResultType,
                        Activator.CreateInstance(
                            extractInterfaceOptionsResultType,
                            false, // isCancelled
                            argExtractableMembers,
                            argDefaultInterfaceName,
                            fileName,
                            location,
                            CleanCodeGenOptionsProxy(logMessage).Create()
                        )
                    )

                | _ ->
                    Activator.CreateInstance(
                        extractInterfaceOptionsResultType,
                        false, // isCancelled
                        argExtractableMembers,
                        argDefaultInterfaceName,
                        fileName,
                        location
                    )


type MoveStaticMembersOptionsServiceInterceptor(_logMessage) =
    interface IInterceptor with
        member __.Intercept(invocation: IInvocation) =

            match invocation.Method.Name with
            | "GetMoveMembersToTypeOptions" ->
                let _argDocument = invocation.Arguments[0] :?> Document
                let _argOriginalType = invocation.Arguments[1] :?> INamedTypeSymbol
                let argSelectedMembers = invocation.Arguments[2] :?> ImmutableArray<ISymbol>

                let featuresAssembly = Assembly.Load "Microsoft.CodeAnalysis.Features"

                let msmOptionsType =
                    featuresAssembly.GetType "Microsoft.CodeAnalysis.MoveStaticMembers.MoveStaticMembersOptions"
                    |> nonNull "typeof<Microsoft.CodeAnalysis.MoveStaticMembers.MoveStaticMembersOptions>"

                let newStaticClassName = "NewStaticClass"

                let msmOptions =
                    Activator.CreateInstance(
                        msmOptionsType,
                        newStaticClassName + ".cs",
                        newStaticClassName,
                        argSelectedMembers,
                        false |> box
                    )

                invocation.ReturnValue <- msmOptions

            | _ -> NotImplementedException(string invocation.Method) |> raise


type RemoteHostClientProviderInterceptor(_logMessage) =
    interface IInterceptor with
        member __.Intercept(invocation: IInvocation) =

            match invocation.Method.Name with
            | "TryGetRemoteHostClientAsync" ->
                let workspacesAssembly = Assembly.Load "Microsoft.CodeAnalysis.Workspaces"

                let remoteHostClientType =
                    workspacesAssembly.GetType "Microsoft.CodeAnalysis.Remote.RemoteHostClient"
                    |> nonNull "GetType(Microsoft.CodeAnalysis.Remote.RemoteHostClient)"

                invocation.ReturnValue <- Task.fromResult (remoteHostClientType, null)

            | _ -> NotImplementedException(string invocation.Method) |> raise


/// Answers IWorkspaceConfigurationService with SourceGeneratorExecution = Balanced: once a
/// project's generators have run, an edit reuses their output instead of rerunning them on
/// every keystroke (generators Roslyn marks as required, like Razor's, still rerun).
type WorkspaceConfigurationServiceInterceptor() =
    static let balancedOptions =
        let workspacesAssembly = Assembly.Load "Microsoft.CodeAnalysis.Workspaces"

        let optionsType =
            workspacesAssembly.GetType "Microsoft.CodeAnalysis.Host.WorkspaceConfigurationOptions"
            |> nonNull "GetType(Microsoft.CodeAnalysis.Host.WorkspaceConfigurationOptions)"

        let preferenceType =
            workspacesAssembly.GetType "Microsoft.CodeAnalysis.Host.SourceGeneratorExecutionPreference"
            |> nonNull "GetType(Microsoft.CodeAnalysis.Host.SourceGeneratorExecutionPreference)"

        let balanced = Enum.Parse(preferenceType, "Balanced")
        Activator.CreateInstance(optionsType, [| balanced; box false |])

    interface IInterceptor with
        member __.Intercept(invocation: IInvocation) =
            match invocation.Method.Name with
            | "get_Options" -> invocation.ReturnValue <- balancedOptions
            | _ -> NotImplementedException(string invocation.Method) |> raise


/// What `MSBuildWorkspace` asks for the loader of the analyzers and source generators it
/// loads (`IAnalyzerService`). Roslyn's default hands out a plain `AnalyzerAssemblyLoader`,
/// which keeps each DLL open: on Windows a user's generator then can't be rebuilt while the
/// server runs (#312). This one hands out Roslyn's shared shadow-copying loader instead
/// (`IAnalyzerAssemblyLoaderProvider.SharedShadowCopyLoader`), which loads copies.
type ShadowCopyingAnalyzerService(loader: IAnalyzerAssemblyLoader) =
    interface IAnalyzerService with
        member _.GetLoader() = loader

type WorkspaceServicesInterceptor() =
    // A ProxyGenerator caches generated proxy *types* per instance; creating a
    // fresh generator on every intercepted GetService call defeats that cache
    // and emits a new (uncollectible) dynamic assembly per call.
    static let generator = ProxyGenerator()

    let logger = Logging.getLoggerByName "WorkspaceServicesInterceptor"

    static let workspaceConfigurationServiceTypeName =
        "Microsoft.CodeAnalysis.Host.IWorkspaceConfigurationService"

    static let analyzerAssemblyLoaderProviderTypeName =
        "Microsoft.CodeAnalysis.Host.IAnalyzerAssemblyLoaderProvider"

    // Roslyn exports a default for this service, so it never reaches the null branch below;
    // it is read on every compilation, so build the proxy once.
    static let workspaceConfigurationService =
        lazy
            (let serviceType =
                Assembly.Load("Microsoft.CodeAnalysis.Workspaces").GetType workspaceConfigurationServiceTypeName
                |> nonNull "GetType(IWorkspaceConfigurationService)"

             lock generator (fun () ->
                 generator.CreateInterfaceProxyWithoutTarget(serviceType, WorkspaceConfigurationServiceInterceptor())))

    interface IInterceptor with
        member __.Intercept(invocation: IInvocation) =
            invocation.Proceed()

            if
                invocation.Method.Name = "GetService"
                && invocation.GenericArguments[0].FullName = workspaceConfigurationServiceTypeName
            then
                invocation.ReturnValue <- workspaceConfigurationService.Value

            elif
                invocation.Method.Name = "GetService"
                && invocation.GenericArguments[0] = typeof<IAnalyzerService>
            then
                // the loader provider is internal: ask the services for it by reflection
                let loaderProviderType =
                    Assembly.Load("Microsoft.CodeAnalysis.Workspaces").GetType analyzerAssemblyLoaderProviderTypeName
                    |> nonNull "GetType(IAnalyzerAssemblyLoaderProvider)"

                let loaderProvider =
                    invocation.Method
                        .GetGenericMethodDefinition()
                        .MakeGenericMethod(loaderProviderType)
                        .Invoke(invocation.InvocationTarget, [||])
                    |> nonNull "GetService<IAnalyzerAssemblyLoaderProvider>()"

                let loader =
                    loaderProviderType.GetProperty("SharedShadowCopyLoader")
                    |> nonNull "IAnalyzerAssemblyLoaderProvider.SharedShadowCopyLoader"
                    |> _.GetValue(loaderProvider)
                    :?> IAnalyzerAssemblyLoader

                invocation.ReturnValue <- ShadowCopyingAnalyzerService(loader)

            elif invocation.Method.Name = "GetService" && invocation.ReturnValue = null then
                let updatedReturnValue =
                    let serviceType = invocation.GenericArguments[0]

                    // Castle's ProxyGenerator/ModuleScope has known thread-safety hazards
                    // around concurrent proxy type generation/instantiation for distinct
                    // types (see castleproject/Core#390). GetService can be invoked
                    // concurrently from many Roslyn worker threads, so serialize access to
                    // the shared generator. `lock` is re-entrant per-thread, so a nested
                    // call on the same thread (e.g. via invocation.Proceed() further up, or
                    // one interceptor constructing another) won't self-deadlock the way a
                    // SemaphoreSlim(1,1) would.
                    lock generator (fun () ->
                        match serviceType.FullName with
                        | "Microsoft.CodeAnalysis.Options.ILegacyGlobalOptionsWorkspaceService" ->
                            let interceptor = LegacyWorkspaceOptionServiceInterceptor()
                            generator.CreateInterfaceProxyWithoutTarget(serviceType, interceptor)

                        | "Microsoft.CodeAnalysis.PickMembers.IPickMembersService" ->
                            let interceptor = PickMembersServiceInterceptor()
                            generator.CreateInterfaceProxyWithoutTarget(serviceType, interceptor)

                        | "Microsoft.CodeAnalysis.ExtractClass.IExtractClassOptionsService" ->
                            let interceptor = ExtractClassOptionsServiceInterceptor()
                            generator.CreateInterfaceProxyWithoutTarget(serviceType, interceptor)

                        | "Microsoft.CodeAnalysis.ExtractInterface.IExtractInterfaceOptionsService" ->
                            let interceptor = ExtractInterfaceOptionsServiceInterceptor()
                            generator.CreateInterfaceProxyWithoutTarget(serviceType, interceptor)

                        | "Microsoft.CodeAnalysis.MoveStaticMembers.IMoveStaticMembersOptionsService" ->
                            let interceptor = MoveStaticMembersOptionsServiceInterceptor()
                            generator.CreateInterfaceProxyWithoutTarget(serviceType, interceptor)

                        | "Microsoft.CodeAnalysis.Remote.IRemoteHostClientProvider" ->
                            let interceptor = RemoteHostClientProviderInterceptor()
                            generator.CreateInterfaceProxyWithoutTarget(serviceType, interceptor)

                        | "Microsoft.CodeAnalysis.SourceGeneratorTelemetry.ISourceGeneratorTelemetryCollectorWorkspaceService"
                        | "Microsoft.CodeAnalysis.CodeRefactorings.PullMemberUp.Dialog.IPullMemberUpOptionsService"
                        | "Microsoft.CodeAnalysis.Packaging.IPackageInstallerService"
                        | "Microsoft.CodeAnalysis.SourceGeneratorTelemetry.ISourceGeneratorTelemetryReporterWorkspaceService" ->
                            // supress "GetService failed" messages for these services
                            null

                        | _ ->
                            logger.LogDebug("GetService failed for {serviceType}", serviceType.FullName)
                            null)

                invocation.ReturnValue <- updatedReturnValue


/// System.Composition only copies metadata properties declared directly on the
/// concrete metadata attribute type. Roslyn's embedded-language export attribute
/// derives from a metadata attribute whose Name/Languages/Identifiers properties
/// are declared on the base type, so those values are otherwise lost. The exports
/// are discovered, but their metadata is empty and Roslyn filters every embedded
/// classifier out of the composition.
///
/// Preserve the normal attributed model and materialize the inherited Roslyn
/// embedded-language metadata properties as ordinary ExportMetadata attributes.
type private RoslynEmbeddedLanguageMefAttributeProvider() =
    inherit AttributedModelProvider()

    let tryFindInheritedMetadataAttributeType (attributeType: Type) =
        let rec loop (candidate: Type) =
            if isNull candidate || candidate = typeof<Attribute> then
                None
            elif
                candidate.FullName = "Microsoft.CodeAnalysis.EmbeddedLanguages.ExportEmbeddedLanguageFeatureServiceAttribute"
                && candidate.IsDefined(typeof<MetadataAttributeAttribute>, false)
            then
                Some candidate
            else
                loop candidate.BaseType

        loop attributeType.BaseType

    let inheritedMetadataAttributes (attribute: Attribute) : seq<Attribute> =
        match tryFindInheritedMetadataAttributeType (attribute.GetType()) with
        | None -> Seq.empty
        | Some metadataAttributeType ->
            metadataAttributeType.GetProperties(
                BindingFlags.Instance
                ||| BindingFlags.Public
                ||| BindingFlags.NonPublic
                ||| BindingFlags.DeclaredOnly
            )
            |> Seq.filter (fun property -> property.CanRead && property.GetIndexParameters().Length = 0)
            |> Seq.map (fun property ->
                ExportMetadataAttribute(property.Name, property.GetValue(attribute)) :> Attribute)

    let augmentAttributes (attributes: Attribute seq) : IEnumerable<Attribute> = seq {
        for attribute in attributes do
            yield attribute
            yield! inheritedMetadataAttributes attribute
    }

    override _.GetCustomAttributes(reflectedType: Type, memberInfo: MemberInfo) =
        let attributes =
            if not (memberInfo :? Type) && memberInfo.DeclaringType <> reflectedType then
                Seq.empty
            else
                Attribute.GetCustomAttributes(memberInfo, false)

        augmentAttributes attributes

    override _.GetCustomAttributes(reflectedType: Type, parameterInfo: ParameterInfo) =
        Attribute.GetCustomAttributes(parameterInfo, false) |> augmentAttributes


type CSharpLspHostServices() =
    inherit HostServices()

    static let hostServices =
        let composition =
            ContainerConfiguration()
                .WithAssemblies(MSBuildMefHostServices.DefaultAssemblies, RoslynEmbeddedLanguageMefAttributeProvider())
                .CreateContainer()

        MefHostServices.Create(composition)

    member private _.hostServices = hostServices

    override this.CreateWorkspaceServices(workspace: Workspace) =
        // Ugly but we can't:
        // 1. use Castle since there is no default constructor of MefHostServices.
        // 2. call this.hostServices.CreateWorkspaceServices directly since it's internal.
        let createWorkspaceServicesMI =
            this.hostServices
                .GetType()
                .GetMethod("CreateWorkspaceServices", BindingFlags.Instance ||| BindingFlags.NonPublic)
            |> nonNull (sprintf "no %s.CreateWorkspaceServices()" (this.hostServices.GetType() |> string))

        let services =
            createWorkspaceServicesMI.Invoke(this.hostServices, [| workspace |])
            |> Unchecked.unbox<HostWorkspaceServices>

        let generator = ProxyGenerator()
        let interceptor = WorkspaceServicesInterceptor()
        generator.CreateClassProxyWithTarget(services, interceptor)
