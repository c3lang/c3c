// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
fn void main()
{
	foo::Bar{3} x;
}
module foo <$Typeof(foo::Bar{1}::size) X>; // #error: Circular dependency
struct Bar { int x; }
