// #opt: --use-stdlib=no
// #opt: --no-entry
module attrs;
attrmacro @Inner(l = $$LINE) = @tag("l", l);
attrmacro @Outer = @Inner;
attrmacro @OuterBody = @tag("l", $$LINE);
attrmacro @Twice = @Outer;

module genn <Type>;
import attrs;
struct Holder
{
	Type a @Outer;
	Type b @OuterBody;
	Type c @Twice;
}
fn void f()
{
	Type x @Twice;
	$assert $reflect(x).get_tag("l") == 17;
}
macro g()
{
	Type x @Twice;
	$assert $reflect(x).get_tag("l") == $$LINE;
}

module test;
import genn;
macro outer() { genn::g{int}(); }
fn void main()
{
	$assert $reflect(genn::Holder{int}.a).get_tag("l") == 11;
	$assert $reflect(genn::Holder{int}.b).get_tag("l") == 12;
	$assert $reflect(genn::Holder{int}.c).get_tag("l") == 13;
	genn::f{int}();
	genn::g{int}();
	outer();
}
