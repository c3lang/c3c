// #opt: --use-stdlib=no
// #opt: --no-entry
enum Foo
{
	ABC
}
typedef Abc = int;
fn void main()
{
	Abc d = Foo.ABC; // #error: to 'Abc'
}
