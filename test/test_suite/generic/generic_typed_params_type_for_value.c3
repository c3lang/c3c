// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
import foo;
fn void main()
{
	foo::Sized{int} x; // #error: It is not possible to cast 'typeid' to 'char'
}
module foo <char SIZE>;
struct Sized { int[SIZE] x; }
