// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
struct Foo <Type> @if(false) { Type a; }
struct Baz <.Foo> { Type b; }
fn void main()
{
	Baz{int} b;
}
