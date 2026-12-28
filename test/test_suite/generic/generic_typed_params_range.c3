// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
fn void main()
{
	foo::Bar{300} x; // #error: The value '300' is out of range for 'char'
}
module foo <char SIZE>;
struct Bar { int[SIZE] x; }
