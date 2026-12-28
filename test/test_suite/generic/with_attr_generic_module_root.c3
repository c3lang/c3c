// #opt: --use-stdlib=no
// #opt: --no-entry
module foo <Type>;
struct Foo { Type a; }

module foo;
struct Bar <.Foo> { Foo f; Type b; }

module foo <.Foo>;
struct Baz { Bar r; Type c; }

module test;
import foo;
fn void main()
{
	foo::Baz{int} z;
	$assert $Typeof(z.c)::typeid == int::typeid;
	$assert $Typeof(z.r)::typeid == foo::Bar{int}::typeid;
	$assert $Typeof(z.r.f)::typeid == foo::Foo{int}::typeid;
}
