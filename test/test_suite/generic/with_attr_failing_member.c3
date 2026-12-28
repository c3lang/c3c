// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
struct Foo <Type> { Type a; }
struct Baz <.Foo> { char[Type::size - 8] pad; } // #error: negative

fn void main()
{
	Foo{int} f;
}
