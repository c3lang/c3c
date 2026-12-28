// #opt: --use-stdlib=no
// #opt: --no-entry
module gen <Type, COUNT>;
const int SZ = Type::size * COUNT;
attrmacro @Body = @align(Type::size * 2);
attrmacro @Param(x) = @align(Type::size * x);
attrmacro @Default(x = COUNT) = @align(Type::size * x);
attrmacro @Nested = @Default;
attrmacro @Const = @align(SZ);
attrmacro @Typed(Type x) = @tag("value", x), @tag("name", Type::name);
struct Body { char a @Body; }
struct Param { char a @Param(8); }
struct Default { char a @Default; }
struct Nested { char a @Nested; }
struct Const { char a @Const; }
struct Typed { char a @Typed(3); }
fn void local()
{
	char c @Nested;
	$assert $reflect(c).alignment == Type::size * COUNT;
}

module grouped;
struct Foo <Type> { char a @Bar(2); }
attrmacro @Bar(x) <.Foo> = @align(Type::size * x);

module test;
import gen, grouped;

fn void main()
{
	$assert gen::Body{int, 4}::alignment == 8;
	$assert gen::Body{long, 4}::alignment == 16;
	$assert gen::Param{int, 4}::alignment == 32;
	$assert gen::Default{int, 4}::alignment == 16;
	$assert gen::Default{long, 4}::alignment == 32;
	$assert gen::Nested{int, 4}::alignment == 16;
	$assert gen::Const{int, 4}::alignment == 16;
	$assert $reflect(gen::Typed{int, 4}.a).get_tag("value") == 3;
	$assert $reflect(gen::Typed{int, 4}.a).get_tag("name") == "int";
	$assert $reflect(gen::Typed{long, 4}.a).get_tag("name") == "long";
	gen::local{int, 4}();
	$assert grouped::Foo{int}::alignment == 8;
	$assert grouped::Foo{long}::alignment == 16;
}
