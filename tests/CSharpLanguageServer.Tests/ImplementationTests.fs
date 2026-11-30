module CSharpLanguageServer.Tests.ImplementationTests

open System
open NUnit.Framework
open Ionide.LanguageServerProtocol.Types

open CSharpLanguageServer.Tests.Tooling
open CSharpLanguageServer.Tests.Fixtures

[<Test>]
let testTextDocumentImplementationWorks () =
    use client = rentFixture "genericProject"
    use semanticTokenFile = client.Open "Project/ClassAndInterfaceHierarchy.cs"

    // Test finding implementations of IGreetable.GetGreeting() interface method
    // Line 6 (0-indexed), Character 15 is on "GetGreeting" in "string GetGreeting();"
    let implementationParams0: ImplementationParams =
        { TextDocument = { Uri = semanticTokenFile.Uri }
          Position = { Line = 6u; Character = 15u }
          WorkDoneToken = None
          PartialResultToken = None }

    let implementation0: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implementationParams0)

    // Should find implementations in Person (line 18) and Student (line 33)
    match implementation0 with
    | Some(U2.C1(U2.C2 locations)) ->
        Assert.That(locations.Length, Is.EqualTo(1))
        // Verify first implementation (Person.GetGreeting)
        Assert.That(locations[0].Uri, Is.EqualTo(semanticTokenFile.Uri))
        Assert.That(locations[0].Range.Start.Line, Is.EqualTo(18u))

    | _ -> failwithf "Some Location[] was expected but %s received" (string implementation0)

[<Test>]
let testImplementationOnConcreteClassWorks () =
    // PR #360: FindDerivedClassesAsync is now called for class symbols.
    // Cursor on `Person` (concrete class) should return Student as a derived class.
    use client = rentFixture "genericProject"
    use hierarchyFile = client.Open "Project/ClassAndInterfaceHierarchy.cs"

    // Line 9 (0-indexed), Character 6 is on "Person" in "class Person : IGreetable"
    let implParams: ImplementationParams =
        { TextDocument = { Uri = hierarchyFile.Uri }
          Position = { Line = 9u; Character = 6u }
          WorkDoneToken = None
          PartialResultToken = None }

    let result: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implParams)

    // Should find Student (line 24) as the class derived from Person
    match result with
    | Some(U2.C1(U2.C2 locations)) ->
        Assert.That(locations.Length, Is.EqualTo(1))
        Assert.That(locations[0].Uri, Is.EqualTo(hierarchyFile.Uri))
        Assert.That(locations[0].Range.Start.Line, Is.EqualTo(24u))

    | _ -> failwithf "Some Location[] was expected but %s received" (string result)

[<Test>]
let testImplementationOnConcreteBclMethodFallsBackToDecompilation () =
    // Regression test: textDocument/implementation on a concrete BCL method (Console.WriteLine)
    // should fall back to the symbol's own declaration location. With useMetadataUris=true this
    // means decompilation is triggered and a csharp: URI is returned, just like textDocument/definition.
    use client = rentFixture "genericProject"
    use classFile = client.Open "Project/Class.cs"

    // Class.cs line 7 (0-indexed): Console.WriteLine(str);
    //                                       ^^^^^^^^^
    //                                       char 16–25
    let implParams: ImplementationParams =
        { TextDocument = { Uri = classFile.Uri }
          Position = { Line = 7u; Character = 16u }
          WorkDoneToken = None
          PartialResultToken = None }

    let result: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implParams)

    // Should return decompiled location(s) for Console.WriteLine — all pointing at
    // the System.Console decompiled document. Multiple overloads with the same arity
    // may be returned (same as textDocument/definition), but every URI must be exact.
    let expectedUri =
        client.SolutionDir
        |> Uri
        |> string
        |> _.Substring("file:///".Length)
        |> sprintf "csharp:/%s/Project/Project.csproj/decompiled/System.Console.cs"

    match result with
    | Some(U2.C1(U2.C2 locations)) ->
        Assert.That(locations.Length > 0, Is.True, "Expected at least one location")

        for loc in locations do
            Assert.That(loc.Uri, Is.EqualTo(expectedUri))

    | _ -> failwithf "Some Location[] was expected but %s received" (string result)

[<Test>]
let testImplementationOnAbstractClassWorks () =
    // PR #360: Cursor on an abstract class symbol should return all derived classes.
    // `Animal` (abstract, line 39) has one direct subclass: Dog (line 44).
    use client = rentFixture "genericProject"
    use hierarchyFile = client.Open "Project/ClassAndInterfaceHierarchy.cs"

    // Line 39 (0-indexed), Character 15 is on "Animal" in "abstract class Animal"
    let implParams: ImplementationParams =
        { TextDocument = { Uri = hierarchyFile.Uri }
          Position = { Line = 39u; Character = 15u }
          WorkDoneToken = None
          PartialResultToken = None }

    let result: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implParams)

    // Should find Dog (line 44) as the class derived from Animal
    match result with
    | Some(U2.C1(U2.C2 locations)) ->
        Assert.That(locations.Length, Is.EqualTo(1))
        Assert.That(locations[0].Uri, Is.EqualTo(hierarchyFile.Uri))
        Assert.That(locations[0].Range.Start.Line, Is.EqualTo(44u))

    | _ -> failwithf "Some Location[] was expected but %s received" (string result)

[<Test>]
let testImplementationOnInterfaceTypeWorks () =
    // Regression check for PR #360: cursor on an interface type (not a method) should
    // still return the implementing class (Person), not break due to the new class-path.
    use client = rentFixture "genericProject"
    use hierarchyFile = client.Open "Project/ClassAndInterfaceHierarchy.cs"

    // Line 4 (0-indexed), Character 10 is on "IGreetable" in "interface IGreetable"
    let implParams: ImplementationParams =
        { TextDocument = { Uri = hierarchyFile.Uri }
          Position = { Line = 4u; Character = 10u }
          WorkDoneToken = None
          PartialResultToken = None }

    let result: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implParams)

    // FindImplementationsAsync on an interface type returns all classes in the
    // hierarchy that carry the implementation: Person (direct implementor, line 9)
    // and Student (inherits the implementation transitively, line 24).
    match result with
    | Some(U2.C1(U2.C2 locations)) ->
        let lines = locations |> Array.map (fun l -> l.Range.Start.Line) |> Array.sort
        Assert.That(locations.Length, Is.EqualTo(2))
        Assert.That(lines, Is.EqualTo(box [| 9u; 24u |]))

    | _ -> failwithf "Some Location[] was expected but %s received" (string result)

[<Test>]
let testImplementationOnVirtualMemberReturnsOverrides () =
    // Issue #434: cursor on a virtual member should return its overrides, not the declaration.
    use client = rentFixture "genericProject"
    use hierarchyFile = client.Open "Project/ClassAndInterfaceHierarchy.cs"

    // Line 18 (0-indexed), Character 26 is on "GetGreeting" in "public virtual string GetGreeting()"
    let implParams: ImplementationParams =
        { TextDocument = { Uri = hierarchyFile.Uri }
          Position = { Line = 18u; Character = 26u }
          WorkDoneToken = None
          PartialResultToken = None }

    let result: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implParams)

    // Should find Student.GetGreeting (line 33) as the override
    match result with
    | Some(U2.C1(U2.C2 locations)) ->
        Assert.That(locations.Length, Is.EqualTo(1))
        Assert.That(locations[0].Uri, Is.EqualTo(hierarchyFile.Uri))
        Assert.That(locations[0].Range.Start.Line, Is.EqualTo(33u))

    | _ -> failwithf "Some Location[] was expected but %s received" (string result)

[<Test>]
let testImplementationOnAbstractMemberReturnsOverrides () =
    // Issue #434: cursor on an abstract member should return its overrides, not the declaration.
    use client = rentFixture "genericProject"
    use hierarchyFile = client.Open "Project/ClassAndInterfaceHierarchy.cs"

    // Line 41 (0-indexed), Character 27 is on "Sound" in "public abstract string Sound()"
    let implParams: ImplementationParams =
        { TextDocument = { Uri = hierarchyFile.Uri }
          Position = { Line = 41u; Character = 27u }
          WorkDoneToken = None
          PartialResultToken = None }

    let result: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implParams)

    // Should find Dog.Sound (line 46) as the override
    match result with
    | Some(U2.C1(U2.C2 locations)) ->
        Assert.That(locations.Length, Is.EqualTo(1))
        Assert.That(locations[0].Uri, Is.EqualTo(hierarchyFile.Uri))
        Assert.That(locations[0].Range.Start.Line, Is.EqualTo(46u))

    | _ -> failwithf "Some Location[] was expected but %s received" (string result)

[<Test>]
let testImplementationOnVirtualMemberWithoutOverridesReturnsNothing () =
    // Issue #434: a source symbol with no implementations should not fall back to its own
    // declaration -- clients must be able to tell "no implementations" from "you are here".
    use client = rentFixture "genericProject"
    use hierarchyFile = client.Open "Project/ClassAndInterfaceHierarchy.cs"

    // Line 51 (0-indexed), Character 26 is on "Name" in "public virtual string Name()"
    let implParams: ImplementationParams =
        { TextDocument = { Uri = hierarchyFile.Uri }
          Position = { Line = 51u; Character = 26u }
          WorkDoneToken = None
          PartialResultToken = None }

    let result: U2<Definition, DefinitionLink array> option =
        client.Request("textDocument/implementation", implParams)

    match result with
    | None -> ()
    | Some(U2.C1(U2.C2 locations)) -> Assert.That(locations, Is.Empty)
    | _ -> failwithf "None or empty Location[] was expected but %s received" (string result)

[<Test>]
let testImplementationWorksOnTagHelperInRazorFile () =
    use client = rentFixture "razorProject"
    use markupCshtmlFile = client.Open("Project/Views/Home/Markup.cshtml")

    // <environment include="Development">
    let implementationParams: ImplementationParams =
        { TextDocument = { Uri = markupCshtmlFile.Uri }
          Position = { Line = 5u; Character = 6u }
          WorkDoneToken = None
          PartialResultToken = None }

    let implementation: Declaration option =
        client.Request("textDocument/implementation", implementationParams)

    match implementation with
    | Some(U2.C2 [| location |]) -> Assert.That(location.Uri, Does.Contain "EnvironmentTagHelper")
    | _ -> failwithf "one Location was expected but %A received" implementation
