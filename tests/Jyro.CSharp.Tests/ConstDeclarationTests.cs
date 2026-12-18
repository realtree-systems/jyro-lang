using System.Linq;
using RealTree.Jyro;
using Xunit;

namespace JyroHostSurface;

public class ConstDeclarationTests
{
    private static JyroObject RunOk(string source, JyroLibrary? library = null)
    {
        var compiler = new JyroCompiler().WithStdlib().WithSource(source);
        if (library is not null)
        {
            compiler = compiler.AddLibrary(library);
        }

        var compiled = compiler.Compile();
        Assert.True(compiled.IsSuccess, string.Join("; ", compiled.Messages.Select(m => m.ToString())));
        Assert.True(compiled.TryGetValue(out var program));

        var result = new JyroRunner(program!).WithInput(new JyroObject()).Execute();
        Assert.True(result.IsSuccess, string.Join("; ", result.Messages.Select(m => m.ToString())));
        Assert.True(result.TryGetValue(out var value));
        return Assert.IsType<JyroObject>(value);
    }

    private static JyroResult<CompiledProgram> Compile(string source) =>
        new JyroCompiler().WithStdlib().WithSource(source).Compile();

    [Fact]
    public void Typed_and_untyped_const_declarations_bind_values_like_var()
    {
        var obj = RunOk("""
            const pi: number = 3.1415926
            const greeting: string = "hello"
            const flag: boolean = true
            const nothing: null = null
            const anyVal: any = 42
            const inferred = pi * 2
            const fn: function = x => x + 1
            Output.pi = pi
            Output.greeting = greeting
            Output.flag = flag
            Output.nothing = nothing
            Output.anyVal = anyVal
            Output.inferred = inferred
            Output.fnResult = Map([4], fn)[0]
            """);

        Assert.Equal(3.1415926m, Assert.IsType<JyroNumber>(obj["pi"]).DecimalValue);
        Assert.Equal("hello", Assert.IsType<JyroString>(obj["greeting"]).Value);
        Assert.True(Assert.IsType<JyroBoolean>(obj["flag"]).Value);
        Assert.IsType<JyroNull>(obj["nothing"]);
        Assert.Equal(42m, Assert.IsType<JyroNumber>(obj["anyVal"]).DecimalValue);
        Assert.Equal(6.2831852m, Assert.IsType<JyroNumber>(obj["inferred"]).DecimalValue);
        Assert.Equal(5m, Assert.IsType<JyroNumber>(obj["fnResult"]).DecimalValue);
    }

    [Theory]
    [InlineData("const x = 1\nx = 2")]
    [InlineData("const x = 1\nx += 2")]
    [InlineData("const x = 1\nx -= 2")]
    [InlineData("const x = 1\nx *= 2")]
    [InlineData("const x = 1\nx /= 2")]
    [InlineData("const x = 1\nx %= 2")]
    [InlineData("const s = \"a\"\ns &= \"b\"")]
    [InlineData("const x = 1\nx++")]
    [InlineData("const x = 1\n++x")]
    [InlineData("const x = 1\nx--")]
    [InlineData("const x = 1\n--x")]
    [InlineData("const x = 1\nif true then\n  x = 2\nend")]
    [InlineData("const x = 1\nvar f = () => x++")]
    public void Reassigning_or_incrementing_a_const_is_a_compile_error(string source)
    {
        var compiled = Compile(source);

        Assert.False(compiled.IsSuccess);
        Assert.Contains(compiled.Messages, m => m.Code == MessageCode.ConstantIsReadOnly && m.Stage == MessageStage.Validate);
    }

    [Fact]
    public void Const_binding_allows_mutating_object_properties_and_array_elements()
    {
        var obj = RunOk("""
            const cfg: object = { count: 1, dropMe: true }
            cfg.count = 2
            cfg.count++
            cfg.added = "ok"
            delete cfg.dropMe
            const items: array = [10, 20]
            items[0] = 99
            Output.count = cfg.count
            Output.added = cfg.added
            Output.hasDropped = cfg.dropMe is not null
            Output.first = items[0]
            """);

        Assert.Equal(3m, Assert.IsType<JyroNumber>(obj["count"]).DecimalValue);
        Assert.Equal("ok", Assert.IsType<JyroString>(obj["added"]).Value);
        Assert.False(Assert.IsType<JyroBoolean>(obj["hasDropped"]).Value);
        Assert.Equal(99m, Assert.IsType<JyroNumber>(obj["first"]).DecimalValue);
    }

    [Fact]
    public void Shadowing_in_inner_scopes_follows_lexical_rules()
    {
        var obj = RunOk("""
            const x = 1
            if true then
              var x = x + 10
              x = x + 1
              Output.inner = x
            end
            for x in 0 to 2 do
              Output.loopLast = x
            end
            Output.lambda = Map([3], x => x + 5)[0]
            Output.outer = x
            """);

        Assert.Equal(12m, Assert.IsType<JyroNumber>(obj["inner"]).DecimalValue);
        Assert.Equal(1m, Assert.IsType<JyroNumber>(obj["loopLast"]).DecimalValue);
        Assert.Equal(8m, Assert.IsType<JyroNumber>(obj["lambda"]).DecimalValue);
        Assert.Equal(1m, Assert.IsType<JyroNumber>(obj["outer"]).DecimalValue);

        var badInner = Compile("""
            var x = 1
            if true then
              const x = 2
              x = 3
            end
            """);
        Assert.False(badInner.IsSuccess);
        Assert.Contains(badInner.Messages, m => m.Code == MessageCode.ConstantIsReadOnly);

        var outerObj = RunOk("""
            var x = 1
            if true then
              const x = 2
              Output.inner = x
            end
            x = 3
            Output.outer = x
            """);
        Assert.Equal(2m, Assert.IsType<JyroNumber>(outerObj["inner"]).DecimalValue);
        Assert.Equal(3m, Assert.IsType<JyroNumber>(outerObj["outer"]).DecimalValue);
    }

    [Theory]
    [InlineData("const x = 1\nconst x = 2")]
    [InlineData("const x = 1\nvar x = 2")]
    [InlineData("var x = 1\nconst x = 2")]
    public void Redeclaring_in_the_same_scope_is_rejected(string source)
    {
        var compiled = Compile(source);

        Assert.False(compiled.IsSuccess);
        Assert.Contains(compiled.Messages, m => m.Code == MessageCode.VariableAlreadyDeclared);
    }

    [Theory]
    [InlineData("const Input = 1")]
    [InlineData("const Output = 1")]
    public void Const_cannot_bind_reserved_host_names(string source)
    {
        var compiled = Compile(source);

        Assert.False(compiled.IsSuccess);
        Assert.Contains(compiled.Messages, m => m.Code == MessageCode.ReservedName);
    }

    [Theory]
    [InlineData("const x")]
    [InlineData("const x: number")]
    [InlineData("const x: any")]
    [InlineData("const = 1")]
    public void Const_requires_an_initializer(string source)
    {
        var compiled = Compile(source);

        Assert.False(compiled.IsSuccess);
        Assert.Contains(compiled.Messages, m => m.Stage == MessageStage.Parse);
    }

    [Fact]
    public void String_typed_const_enforces_string_addition_rule()
    {
        var compiled = Compile("""
            const s = "hello"
            Output.x = s + 1
            """);

        Assert.False(compiled.IsSuccess);
        Assert.Contains(compiled.Messages, m => m.Code == MessageCode.StringOperandInAddition);
    }

    [Fact]
    public void Const_works_in_function_and_library_bodies_but_not_at_library_top_level()
    {
        var okLib = JyroLibrary.Parse("""
            func CircleArea(r: number)
              const pi: number = 3.1415926
              return pi * r * r
            end
            """);
        Assert.True(okLib.IsSuccess, string.Join("; ", okLib.Messages.Select(m => m.ToString())));
        Assert.True(okLib.TryGetValue(out var library));

        var obj = RunOk("Output.area = CircleArea(2)", library);
        Assert.Equal(12.5663704m, Assert.IsType<JyroNumber>(obj["area"]).DecimalValue);

        var badLib = JyroLibrary.Parse("const pi = 3.1415926");
        Assert.False(badLib.IsSuccess);
        Assert.Contains(badLib.Messages, m => m.Code == MessageCode.LibraryStatementForbidden);
    }

    [Fact]
    public void Const_round_trips_through_jyrx_binary_artifact()
    {
        var bytesResult = new JyroCompiler()
            .WithStdlib()
            .WithSource("""
                const pi: number = 3.1415926
                const scale = 2
                Output.tau = pi * scale
                """)
            .CompileToArtifact();

        Assert.True(bytesResult.IsSuccess, string.Join("; ", bytesResult.Messages.Select(m => m.ToString())));
        Assert.True(bytesResult.TryGetValue(out var bytes));

        var loaded = new JyroArtifactLoader(bytes!).WithStdlib().Load();
        Assert.True(loaded.IsSuccess, string.Join("; ", loaded.Messages.Select(m => m.ToString())));
        Assert.True(loaded.TryGetValue(out var program));

        var result = new JyroRunner(program!).WithInput(new JyroObject()).Execute();
        Assert.True(result.IsSuccess, string.Join("; ", result.Messages.Select(m => m.ToString())));
        Assert.True(result.TryGetValue(out var value));
        Assert.Equal(6.2831852m, Assert.IsType<JyroNumber>(Assert.IsType<JyroObject>(value)["tau"]).DecimalValue);
    }
}
