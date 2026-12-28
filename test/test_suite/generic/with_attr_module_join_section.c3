// #opt: --use-stdlib=no
// #opt: --no-entry
module foo <Type>;
struct Foo { Type a; }

module foo <Type>;
struct Other { char[Type::size - 8] pad; }

module foo <.Foo>;
struct Bar { Foo f; Type b; }

module test;
import foo;
fn void main()
{
	foo::Bar{int} b;
	$assert $Typeof(b.f)::typeid == foo::Foo{int}::typeid;
}
