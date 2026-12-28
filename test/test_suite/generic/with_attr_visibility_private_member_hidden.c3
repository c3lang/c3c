// #opt: --use-stdlib=no
// #opt: --no-entry
module foo;
struct Foo <Type> { Type a; }
struct Baz <.Foo> @private { Type b; }

module test;
import foo;
fn void main()
{
	foo::Foo{int} f;
	foo::Baz{int} b; // #error: private
}
