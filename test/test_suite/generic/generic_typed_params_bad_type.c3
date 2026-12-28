// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
fn void main()
{
	foo::Bar{3} x;
}
module foo <float F>; // #error: Only integer, bool, fault and enum values may be generic arguments
struct Bar { int x; }
