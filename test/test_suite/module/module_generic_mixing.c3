// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
fn void main()
{
	test{int}();
}

module test <Type>;
fn void test()
{
	Type a;
}