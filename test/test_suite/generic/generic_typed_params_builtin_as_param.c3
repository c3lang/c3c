// #opt: --use-stdlib=no
module test;
import foo;
fn void main()
{
	foo::Bar{3} b;
}
module foo <int>; // #error:  A constant identifier was expected after the type
struct Bar { int x; }
