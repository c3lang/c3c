// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import gen;
gen::Foo{double} glb;
fn void main()
{
	$assert $reflect(gen::Foo{double}.a).get_tag("type") == "char";
	$assert $reflect(gen::Foo{double}.b).get_tag("type") == "char";
}

module gen <Type>;
import other;
attrmacro @Nested = @Typed(1);
struct Foo
{
	Type a @Nested;
	Type b @Typed(1);
}

module other;
alias Type = char;
attrmacro @Typed(Type x) = @tag("type", $Typeof(x)::name);
