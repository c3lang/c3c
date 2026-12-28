// #opt: --use-stdlib=no
// #opt: --no-entry
alias Abc = fn void();
typedef Foo @constinit = inline Abc;
struct Bar
{
	inline Abc a;
}
fn void test()
{
}
fn void main()
{
	Foo f = &test;
	Bar b = { &test };
	f();
	b(); // #error: may be invoked
}