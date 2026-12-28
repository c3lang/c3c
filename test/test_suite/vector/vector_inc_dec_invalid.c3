// #opt: --use-stdlib=no
faultdef OOPS;

fn void test_bool()
{
	bool[<2>] b;
	b++; // #error: The expression must be
}

fn void test_bool2()
{
	bool[<2>] b;
	--b; // #error: The expression must be
}

fn void test_fault()
{
	fault[<2>] f = { OOPS, OOPS };
	f++; // #error: The expression must be
}

fn void test_typeid()
{
	typeid[<2>] t = { int::typeid, int::typeid };
	t--; // #error: The expression must be
}
