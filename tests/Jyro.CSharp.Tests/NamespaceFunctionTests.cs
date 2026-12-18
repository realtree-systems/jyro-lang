using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using Xunit;
using RealTree.Jyro;

namespace JyroHostSurface;

public class NamespaceFunctionTests
{
    private sealed class TagFunction : JyroFunctionBase
    {
        private readonly string _prefix;
        private readonly FunctionEffect _effect;
        private readonly Action<JyroCallSite>? _onCheck;

        public TagFunction(
            string name,
            string prefix,
            FunctionEffect effect = FunctionEffect.Pure,
            Action<JyroCallSite>? onCheck = null)
            : base(name, JyroFunctionSignature.Create(ParameterType.String, Parameter.Required("value", ParameterType.String)))
        {
            _prefix = prefix;
            _effect = effect;
            _onCheck = onCheck;
        }

        public override FunctionEffect Effect => _effect;

        public override void CheckCall(JyroCallSite site) => _onCheck?.Invoke(site);

        public override JyroValue Execute(IReadOnlyList<JyroValue> args, JyroExecutionContext ctx) =>
            new JyroString($"{_prefix}:{args.GetString(0)}");
    }

    [Fact]
    public void ScriptFunctions_SameShortNameInDifferentNamespaces_DisambiguatedByQualifier()
    {
        var source = """
            func contoso::Insert(x)
                return "contoso:" & x
            end
            func fabrikam::Insert(x)
                return "fabrikam:" & x
            end
            Output.a = contoso::Insert("one")
            Output.b = fabrikam::Insert("two")
            """;

        var compiled = new JyroCompiler().WithSource(source).CompileOrThrow();
        var result = new JyroRunner(compiled).ExecuteOrThrow().AsObject();
        Assert.Equal("contoso:one", result["a"].AsString().Value);
        Assert.Equal("fabrikam:two", result["b"].AsString().Value);
    }

    [Fact]
    public void ScriptFunctions_AmbiguousUnqualifiedCall_ReportsAmbiguousFunction()
    {
        var source = """
            func contoso::Insert(x)
                return "contoso:" & x
            end
            func fabrikam::Insert(x)
                return "fabrikam:" & x
            end
            Output.x = Insert("one")
            """;

        var result = new JyroCompiler().WithSource(source).Compile();
        Assert.False(result.IsSuccess);
        var error = Assert.Single(result.Messages, m => m.Code == MessageCode.AmbiguousFunction);
        Assert.Equal(MessageStage.Link, error.Stage);
        Assert.Contains("contoso::Insert", error.Message);
        Assert.Contains("fabrikam::Insert", error.Message);
    }

    [Fact]
    public void ScriptFunction_UniqueNamespacedFunction_CallableUnqualifiedAndQualified()
    {
        var source = """
            func contoso::Greet(name)
                return "hi " & name
            end
            Output.short = Greet("ada")
            Output.full = contoso::Greet("grace")
            """;

        var compiled = new JyroCompiler().WithSource(source).CompileOrThrow();
        var result = new JyroRunner(compiled).ExecuteOrThrow().AsObject();
        Assert.Equal("hi ada", result["short"].AsString().Value);
        Assert.Equal("hi grace", result["full"].AsString().Value);
    }

    [Fact]
    public void StdlibCoexistence_ExactUnqualifiedMatchWinsAndNamespacedFunctionDoesNotOverrideStdlib()
    {
        var source = """
            func contoso::Insert(value)
                return "custom:" & value
            end
            Output.stdlibResult = Insert(["a", "c"], 1, "b")
            Output.namespacedResult = contoso::Insert("x")
            """;

        var compiled = new JyroCompiler().WithStdlib().WithSource(source).CompileOrThrow();
        var result = new JyroRunner(compiled).ExecuteOrThrow().AsObject();
        var arr = result["stdlibResult"].AsArray();
        Assert.Equal(3, arr.Count);
        Assert.Equal("b", arr[1].AsString().Value);
        Assert.Equal("custom:x", result["namespacedResult"].AsString().Value);
    }

    [Fact]
    public void HostFunctions_NamespacedRegistration_ResolvesUnqualifiedWhenUniqueAndRefusesWhenAmbiguous()
    {
        var unique = new TagFunction("alpha123::Echo", "a");
        var okCompiled = new JyroCompiler()
            .AddFunction(unique)
            .WithSource("""
                Output.u = Echo("hi")
                Output.q = alpha123::Echo("there")
                """)
            .CompileOrThrow();
        var okOut = new JyroRunner(okCompiled).ExecuteOrThrow().AsObject();
        Assert.Equal("a:hi", okOut["u"].AsString().Value);
        Assert.Equal("a:there", okOut["q"].AsString().Value);

        var c1 = new TagFunction("contoso::Tag", "c");
        var c2 = new TagFunction("fabrikam::Tag", "f");

        var ambiguous = new JyroCompiler()
            .AddFunctions(new IJyroFunction[] { c1, c2 })
            .WithSource("""Output.x = Tag("v")""")
            .Compile();
        Assert.False(ambiguous.IsSuccess);
        Assert.Contains(ambiguous.Messages, m => m.Code == MessageCode.AmbiguousFunction);

        var qualified = new JyroCompiler()
            .AddFunctions(new IJyroFunction[] { c1, c2 })
            .WithSource("""
                Output.c = contoso::Tag("v")
                Output.f = fabrikam::Tag("v")
                """)
            .CompileOrThrow();
        var qOut = new JyroRunner(qualified).ExecuteOrThrow().AsObject();
        Assert.Equal("c:v", qOut["c"].AsString().Value);
        Assert.Equal("f:v", qOut["f"].AsString().Value);
    }

    [Fact]
    public void HostFunctions_SameQualifiedNameTwice_ReportsDuplicateFunction()
    {
        var dup = new JyroCompiler()
            .AddFunctions(new IJyroFunction[]
            {
                new TagFunction("contoso::Tag", "1"),
                new TagFunction("contoso::Tag", "2")
            })
            .WithSource("""Output.x = contoso::Tag("v")""")
            .Compile();
        Assert.False(dup.IsSuccess);
        Assert.Contains(dup.Messages, m => m.Code == MessageCode.DuplicateFunction);
    }

    [Fact]
    public void GrammarPositions_PositionalArgNamedArgTernaryObjectAndPostfix_ParseCleanly()
    {
        var source = """
            func Outer(value)
                return "[" & value & "]"
            end
            func v2::MakeObj(label)
                return { name: label }
            end
            func 123::MakeArr(a, b)
                return [a, b]
            end
            var flag = true
            Output.posArg = Outer(contoso::Tag("p"))
            Output.namedArg = Outer(value: fabrikam::Tag("n"))
            Output.ternaryTrue = flag ? contoso::Tag("t") : fabrikam::Tag("f")
            Output.ternaryFalse = not flag ? contoso::Tag("t") : fabrikam::Tag("f")
            Output.objLit = { first: contoso::Tag("1"), second: fabrikam::Tag("2") }
            Output.prop = v2::MakeObj("ok").name
            Output.elem = 123::MakeArr("zero", "one")[1]
            """;

        var compiled = new JyroCompiler()
            .AddFunctions(new IJyroFunction[]
            {
                new TagFunction("contoso::Tag", "c"),
                new TagFunction("fabrikam::Tag", "f")
            })
            .WithSource(source)
            .CompileOrThrow();

        var output = new JyroRunner(compiled).ExecuteOrThrow().AsObject();
        Assert.Equal("[c:p]", output["posArg"].AsString().Value);
        Assert.Equal("[f:n]", output["namedArg"].AsString().Value);
        Assert.Equal("c:t", output["ternaryTrue"].AsString().Value);
        Assert.Equal("f:f", output["ternaryFalse"].AsString().Value);
        Assert.Equal("c:1", output["objLit"].AsObject()["first"].AsString().Value);
        Assert.Equal("f:2", output["objLit"].AsObject()["second"].AsString().Value);
        Assert.Equal("ok", output["prop"].AsString().Value);
        Assert.Equal("one", output["elem"].AsString().Value);
    }

    [Fact]
    public void LibraryAndScript_ScopingAndAmbiguity()
    {
        var library = JyroLibrary.Parse("""
            func contoso::Double(n)
                return n * 2
            end
            func contoso::Quad(n)
                return Double(Double(n))
            end
            """).GetValueOrThrow();

        var script = """
            func fabrikam::Double(n)
                return n * 10
            end
            Output.q = Quad(3)
            Output.c = contoso::Double(3)
            Output.f = fabrikam::Double(3)
            """;

        var compiled = new JyroCompiler()
            .AddLibrary(library)
            .WithSource(script)
            .CompileOrThrow();
        var output = new JyroRunner(compiled).ExecuteOrThrow().AsObject();
        Assert.Equal(12, output["q"].AsNumber().ToInt32());
        Assert.Equal(6, output["c"].AsNumber().ToInt32());
        Assert.Equal(30, output["f"].AsNumber().ToInt32());
    }

    [Fact]
    public void EffectInferenceAndCallCheck_FollowCanonicalNamespacedFunction()
    {
        string? checkedName = null;
        var mutatingFn = new TagFunction(
            "contoso::WriteNote",
            "w",
            FunctionEffect.Mutating,
            site => checkedName = site.Name);

        var ok = new JyroCompiler()
            .AddFunction(mutatingFn)
            .WithSource("""
                func Helper(v)
                    return WriteNote(v)
                end
                Output.x = Helper("hi")
                """)
            .CompileOrThrow();
        Assert.Equal("contoso::WriteNote", checkedName);
        Assert.Equal("w:hi", new JyroRunner(ok).ExecuteOrThrow().AsObject()["x"].AsString().Value);

        var refused = new JyroCompiler()
            .AddFunction(mutatingFn)
            .WithMaxEffect(FunctionEffect.Blocking)
            .WithSource("""
                func Helper(v)
                    return WriteNote(v)
                end
                Output.x = Helper("hi")
                """)
            .Compile();
        Assert.False(refused.IsSuccess);
        Assert.Contains(refused.Messages, m => m.Code == MessageCode.FunctionEffectExceedsMax);
    }

    [Fact]
    public void BinaryArtifact_CanonicalizesUnqualifiedCall_SurvivesNewConflictingNamespaceOnLoad()
    {
        var alpha = new TagFunction("alpha::Echo", "a");
        var beta = new TagFunction("beta::Echo", "b");

        var bytes = new JyroCompiler()
            .AddFunction(alpha)
            .WithSource("""Output.x = Echo("hello")""")
            .CompileToArtifact()
            .GetValueOrThrow();

        var info = JyroArtifactInfo.Read(bytes).GetValueOrThrow();
        Assert.Contains("alpha::Echo", info.RequiredFunctions);

        // Even when the loading host registers a second namespace with Echo,
        // the artifact binds unambiguously to its canonical alpha::Echo entry.
        var loaded = new JyroArtifactLoader(bytes)
            .AddFunctions(new IJyroFunction[] { alpha, beta })
            .Load()
            .GetValueOrThrow();

        var output = new JyroRunner(loaded).ExecuteOrThrow().AsObject();
        Assert.Equal("a:hello", output["x"].AsString().Value);
    }
}
