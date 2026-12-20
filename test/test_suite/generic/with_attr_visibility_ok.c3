module test;
struct Foo <Type> { Type a; }
struct Baz <.Foo> @private { Type b; }
fn void main()
{
	Baz{int} b;
}
