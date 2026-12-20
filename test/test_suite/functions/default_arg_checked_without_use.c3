fn void test(uint a = x) {} // #error: 'x' could not be found

fn void main()
{
	test(1);
}
