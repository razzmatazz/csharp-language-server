using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.Text;
using System.Text;

namespace TestGenerator;

[Generator]
public class HelloGenerator : IIncrementalGenerator
{
    public void Initialize(IncrementalGeneratorInitializationContext context)
    {
        context.RegisterPostInitializationOutput(ctx =>
        {
            ctx.AddSource("Generated.g.cs", SourceText.From("""
                namespace Generated;
                public static class Hello
                {
                    public static string World => "hello";
                    // Deliberate CS8600: assigning null to a non-nullable string triggers
                    // a warning in nullable-enabled projects, so workspace/diagnostic
                    // would surface it for the generated file — which users cannot fix.
                    public static void Dummy() { string s = null; _ = s; }
                }
                """, Encoding.UTF8));
        });
    }
}

/// Emits <c>Generated.Names.&lt;X&gt;</c> for every class named <c>*Model</c>, so its output
/// depends on the project's own source: a test can tell whether generated code is current.
[Generator]
public class NamesGenerator : IIncrementalGenerator
{
    public void Initialize(IncrementalGeneratorInitializationContext context)
    {
        var modelNames = context.SyntaxProvider
            .CreateSyntaxProvider(
                (node, _) => node is Microsoft.CodeAnalysis.CSharp.Syntax.ClassDeclarationSyntax c
                             && c.Identifier.ValueText.EndsWith("Model"),
                (ctx, _) => ((Microsoft.CodeAnalysis.CSharp.Syntax.ClassDeclarationSyntax)ctx.Node).Identifier.ValueText)
            .Collect();

        context.RegisterSourceOutput(modelNames, (ctx, names) =>
        {
            var source = new StringBuilder("namespace Generated;\npublic static class Names\n{\n");
            foreach (var name in names)
            {
                source.Append($"    public const string {name} = \"{name}\";\n");
            }
            source.Append("}\n");
            ctx.AddSource("Names.g.cs", SourceText.From(source.ToString(), Encoding.UTF8));
        });
    }
}
