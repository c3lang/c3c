// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
fn void main()
{
	foo::Bar{300} x = foo::make(); // #error: 'M' was inferred to be 'int', but 'make' requires 'char'
}
module foo <N>;
struct Bar { int x; }
module foo <char M>;
fn Bar{M} make() => {};
