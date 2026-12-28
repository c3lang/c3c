// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
struct Foo <Type> { Type a; }
struct Bar <Type> { Foo f; } // #error: explicit parameters are needed
fn void main()
{
	Bar{int} b;
}
