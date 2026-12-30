// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
int g;

fn int main()
{
	static uint128 a = (uint128)(uptr)&g; // #error: must be a constant value
	return 0;
}

fn void test_neg()
{
	static uptr a = -(uptr)&g; // #error: must be a constant value
}

fn void test_not()
{
	static uptr a = ~(uptr)&g; // #error: must be a constant value
}

fn void test_narrow()
{
	static char a = (char)(uptr)&g; // #error: must be a constant value
}

fn void test_valid()
{
	static uptr a = (uptr)&g;
	static int[<4>] b = -(int[<4>])1;
	uptr c = ~(uptr)&g;
	uptr d = -(uptr)&g;
	uint128 e = (uint128)(uptr)&g;
	uptr[2] f = { ~(uptr)&g, 1 };
	char h = (char)(uptr)&g;
}
