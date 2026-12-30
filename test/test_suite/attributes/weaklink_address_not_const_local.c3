// #opt: --use-stdlib=no
module test;
extern int a @weaklink;
int c;

macro int pick($x) => $x ? 1 : 2;

fn void test_static()
{
	static bool y = (bool)&c;
	static bool x = (bool)&a; // #error: must be a constant value
}

fn void test_macro()
{
	pick((bool)&c);
	pick((bool)&a); // #error: must always be a compile-time constant
}

fn void test_ct_if()
{
	$if &c:
		int x;
	$endif
	$if &a: // #error: constant
		int y;
	$endif
}
