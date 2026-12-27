module static_constants @feat(!DARWIN);
// Constants that some targets of the C backend can't write as C static initializers.

int g = 5;
int h = 6;
int[4] arr = { 1, 2, 3, 4 };

struct Aligned @align(16) { int* p; int n; }
struct Pack @packed { char c; Aligned a; }

fn int value(Pack p) => *p.a.p * 10 + p.a.n;

Pack[] global_slice = { { 1, { &g, 2 } }, { 1, { &h, 3 } } };
any global_any = &&(Pack){ 1, { &h, 7 } };
Pack? global_opt = { 1, { &g, 4 } };

enum Assoc : (Pack pack, int z)
{
	AA { { 1, { &g, 2 } }, 1 },
	BB { { 1, { &h, 3 } }, 2 },
}

fn int next_static()
{
	static Pack s = { 1, { &g, 2 } };
	static Pack[2] a = { [1] = { 1, { &h, 3 } } };
	const Pack K = { 1, { &h, 4 } };
	s.c++;
	return s.c * 1000 + value(s) + value(a[1]) + value(K);
}

fn Pack[] static_slice()
{
	static Pack[] s = { { 1, { &g, 2 } }, { 1, { &h, 3 } } };
	return s;
}

fn void packed_addresses() @test
{
	assert(value(global_slice[1]) == 63);
	assert(value(*(Pack*)global_any.ptr) == 67);
	assert(value(global_opt!!) == 54);
	Assoc e = BB;
	assert(value(e.pack) == 63 && value(Assoc.AA.pack) == 52 && e.z == 2);
}

fn void packed_addresses_in_statics() @test
{
	assert(next_static() == 2179);
	assert(next_static() == 3179);
	Pack[] s = static_slice();
	char[256] junk;
	junk[..] = 0xFF;
	assert(value(s[0]) == 52 && value(s[1]) == 63 && junk[9] == 0xFF);
}

const int* P = &arr;
int* offset = (int*)&arr + 2;
void* void_offset = (void*)&arr + 8;
int[] sliced = P[1..2];

fn void pointer_offsets() @test
{
	int*[3] ps = { P, &arr[3], (int*)&arr + 1 };
	assert(*ps[0] == 1 && *ps[1] == 4 && *ps[2] == 2);
	assert(*offset == 3 && *(int*)void_offset == 3);
	assert(sliced.len == 2 && sliced[0] == 2 && sliced[1] == 3);
}

bitstruct Wide : uint128 { uint128 a : 0..99; int128 b : 100..127; }
bitstruct WideArray : char[16] { uint128 a : 3..102; bool z : 127; }
bitstruct WideSigned : int128 { int a : 0..31; int b : 96..127; }
bitstruct Big : short @bigendian { int a : 0..3; int b : 4..15; }

Wide wide = { 0x123456789abcdef0123456789, -5 };
WideArray wide_array = { 0x123456789abcdef0123456789, true };
WideSigned[2] wide_signed = { {}, { -7, -8 } };
Big big = { -1, 77 };

fn void bitstructs() @test
{
	assert(wide.a == 0x123456789abcdef0123456789 && wide.b == -5);
	assert(wide_array.a == 0x123456789abcdef0123456789 && wide_array.z);
	assert(wide_signed[1].a == -7 && wide_signed[1].b == -8);
	assert(big.a == -1 && big.b == 77);
}

enum Colour { RED, GREEN, BLUE }
struct Mixed @align(16) { bool b; Colour c; void* p; char[4] s; float f; bool[2] bs; Colour[2] cs; int[<2>] v; }
struct PackMixed @packed { char c; Mixed m; }

PackMixed mixed = { 1, { true, BLUE, (void*)(uptr)0x1234, "abc\0", 1.5, { false, true }, { GREEN, BLUE }, { 7, -8 } } };

fn void packed_values() @test
{
	Mixed m = mixed.m;
	assert(m.b && m.c == BLUE && (uptr)m.p == 0x1234 && m.f == 1.5);
	assert(m.s[0] == 'a' && m.s[2] == 'c' && m.s[3] == 0 && !m.bs[0] && m.bs[1]);
	assert(m.cs[0] == GREEN && m.cs[1] == BLUE && m.v == { 7, -8 });
}

bitstruct Full : uint128 { uint128 a : 0..127; }
bitstruct FullBig : int128 @bigendian { int128 a : 0..127; }

Full full = { 0x123456789abcdef0123456789abcdef };
FullBig full_big = { -5 };

fn void full_width_bitstructs() @test
{
	assert(full.a == 0x123456789abcdef0123456789abcdef && full_big.a == -5);
	Full f = { ~(uint128)0 };
	f.a -= 5;
	FullBig b;
	b.a = -7;
	b.a *= 3;
	assert(f.a == ~(uint128)5 && b.a == -21);
}

struct Listed { int key; int[] list; Pack pack; }
struct Nested { Listed[] lists; Listed[2] both; }

Listed[2] listed = { { 1, { 2, 3 }, { 1, { &g, 2 } } }, { 4, { 5, 6 }, { 1, { &h, 3 } } } };

fn void overwrite_stack(int depth) @noinline
{
	int[64] junk;
	foreach (i, &val : junk) @volatile_store(*val, -1 - (int)i);
	if (depth) overwrite_stack(depth - 1);
}

fn void fill(int[] values) @noinline
{
	foreach (i, &val : values) *val = -1 - (int)i;
}

fn int sum(int[] values) @noinline
{
	int total;
	foreach (val : values) total += val;
	return total;
}

fn void slices_in_globals() @test
{
	overwrite_stack(20);
	assert(sum(listed[0].list) == 5 && sum(listed[1].list) == 11 && value(listed[1].pack) == 63);
}

fn void slices_outlive_their_block() @test
{
	bool run = @volatile_load(g) == 5;
	Listed one;
	Listed[2] two;
	Nested nested;
	if (run)
	{
		one = { 1, { 2, 3 }, {} };
		two = { { 1, { 20, 30 }, {} }, { 2, { 40, 50 }, {} } };
		nested = { { { 1, { 200, 300 }, {} } }, { { 2, { 400, 500 }, {} }, {} } };
	}
	if (run)
	{
		int[2] a;
		int[2] b;
		int[16] c;
		fill(&a);
		fill(&b);
		fill(&c);
		assert(sum(&a) + sum(&b) + sum(&c) == -142);
	}
	overwrite_stack(3);
	assert(sum(one.list) == 5 && sum(two[0].list) == 50 && sum(two[1].list) == 90);
	assert(sum(nested.lists[0].list) == 500 && sum(nested.both[0].list) == 900);
}
