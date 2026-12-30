module global_binary_ops;

bitstruct Foo : int
{
	int a : 0..15;
	int b : 16..31;
}

bitstruct Bar : uint
{
	uint a : 0..31;
}

const Foo FOO = { .a = 123 };
const Foo ZERO = {};
const Foo NEGATIVE = { .a = -8, .b = -1 };
const Bar BAR = { .a = 0x80000000 };

bool and_tt = (int)FOO && true;
bool and_tf = (int)FOO && (int)ZERO;
bool and_ft = (int)ZERO && true;
bool and_ff = (int)ZERO && (int)ZERO;
bool or_tt = (int)FOO || true;
bool or_tf = (int)FOO || false;
bool or_ft = (int)ZERO || (int)FOO;
bool or_ff = (int)ZERO || false;
bool nested = (int)FOO == 123 && ((int)ZERO || (int)FOO > 2);

int shl = (int)FOO << 2;
int shr = (int)FOO >> 2;
int shr_signed = (int)NEGATIVE >> 1;
uint shr_unsigned = (uint)BAR >> 31;
int[<2>] shl_vec = -(int[<2>]){ 4, 2 } << 1;
int[<2>] shr_vec = -(int[<2>]){ 4, 2 } >> 1;

fn void logical() @test
{
	assert(and_tt);
	assert(!and_tf);
	assert(!and_ft);
	assert(!and_ff);
	assert(or_tt);
	assert(or_tf);
	assert(or_ft);
	assert(!or_ff);
	assert(nested);
}

fn void shifts() @test
{
	assert(shl == 492);
	assert(shr == 30);
	assert(shr_signed == -4);
	assert(shr_unsigned == 1);
	assert(shl_vec == { -8, -4 });
	assert(shr_vec == { -2, -1 });
}

fn void static_shifts() @test
{
	static int a = (int)FOO << 2;
	static bool b = (int)FOO && true;
	assert(a == 492 && b);
}
