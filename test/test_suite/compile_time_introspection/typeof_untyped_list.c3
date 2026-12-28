// #opt: --use-stdlib=no
struct Foo { int a; }
fn void a()
{
	typeid a = $Typeof(Foo.a); // #error:  You cannot take the typeid of a compile time type
}