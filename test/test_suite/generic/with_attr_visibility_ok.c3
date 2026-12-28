// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
struct Foo <Type> { Type a; }
struct Baz <.Foo> @private { Type b; }
fn void main()
{
	Baz{int} b;
}
