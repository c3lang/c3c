// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
fn void main()
{
	foo::Bar{3} x;
}
module foo <NoSuchType X>; // #error: 'NoSuchType' could not be found
struct Bar { int x; }
