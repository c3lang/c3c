// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
struct Foo <Type> { Type a; }
struct Baz <.Foo> { Foo f; Type b; }
const SIZE <.Foo> = Type::size;
alias Ptr  <.Foo> = Type*;
fn Type get(Type t) <.Foo> => t;
macro Type get_macro(Type t) <.Foo> => t;

fn void main()
{
	Baz{int} b;
	$assert $Typeof(b.f)::typeid == Foo{int}::typeid;
	$assert $Typeof(b.b)::typeid == int::typeid;
	$assert SIZE{int} == 4;
	$assert SIZE{double} == 8;
	$assert Ptr{short}::typeid == short*::typeid;
	int x = get{int}(1) + get_macro{int}(2);
}
