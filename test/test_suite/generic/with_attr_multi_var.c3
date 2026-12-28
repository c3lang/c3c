// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
struct Foo <Type> @private { Type a; }
int a, b <.Foo> @private;
fn void main()
{
	a{int} = 1;
	b{int} = 2;
}
