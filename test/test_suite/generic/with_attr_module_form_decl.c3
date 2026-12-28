// #opt: --use-stdlib=no
// #opt: --no-entry
module foo;
struct Foo <Type> { Type a; }

module foo <.Foo>;
struct Bar { Foo f; Type b; }
fn Type get(Type t) => t;

module test;
import foo;
fn void main()
{
	foo::Bar{int} b;
	$assert $Typeof(b.f)::typeid == foo::Foo{int}::typeid;
	int x = foo::get{int}(1);
}
