module vector_with_address;
int g; int h; int[4] arr;
struct Foo { uptr[<2>] v; }
uptr[<2>] g1 = { (uptr)&g, 1 };
int*[<2>] g2 = { &g, &arr[1] };
uptr[<2>] g3 = (uptr[<2>])(int*[<2>]){ &g, &arr[1] };
iptr[<2>] g4 = (iptr[<2>])(uptr[<2>]){ (uptr)&g, 1 };
uptr[2] g5 = (uptr[2])(uptr[<2>]){ (uptr)&g, 1 };
uptr[<2>] g6 = (uptr[<2>])(uptr[2]){ (uptr)&g, 1 };
Foo g7 = { { (uptr)&g, 1 } };
int*[<2>] g8 = (int*[<2>])(uptr[<2>]){ (uptr)&g, 0 };
float[<2>] g9 = (float[<2>])(int[<2>]){ 3, 4 };
fn uptr address(void* p) @noinline => (uptr)p;

faultdef ONE, TWO;
bool[<2>] g10 = (bool[<2>])(fault[<2>]){ ONE, {} };
bool[<2>] g11 = (bool[<2>])(typeid[<2>]){ int::typeid, long::typeid };
bool[<2>] g12 = (bool[<2>])(int*[<2>]){ &g, null };

fn void to_bool() @test
{
	assert(g10.x && !g10.y);
	assert(g11.x && g11.y);
	assert(g12.x && !g12.y);
	bool[<2>] a = (bool[<2>])(int*[<2>]){ &arr[1] + 1, null };
	assert(a.x && !a.y);
	bool[<2>] b = (bool[<2>])(void*[<2>]){ (void*)ONE, &g };
	assert(b.x && b.y);
	bool[<2>] c = (bool[<2>])(int*[<2>]){ (int*)((uptr)&g + 4), null };
	assert(c.x && !c.y);
}
const String[] STRS = { "ab", "cde" };
const int[2][3] ROWS = { { 1, 2 }, { 3, 4 }, { 5, 6 } };
String str = STRS[1];
int[2] row = ROWS[2];

fn void const_aggregate_subscripts() @test
{
	assert(str == "cde" && row[1] == 6);
}

fn void globals() @test
{
	assert(g1.x == address(&g) && g1.y == 1);
	assert(address(g2.x) == address(&g) && address(g2.y) == address(&arr) + 4);
	assert(g3.x == address(&g) && g3.y == address(&arr) + 4);
	assert(g4.x == (iptr)address(&g) && g4.y == 1);
	assert(g5[0] == address(&g) && g5[1] == 1);
	assert(g6.x == address(&g) && g6.y == 1);
	assert(g7.v.x == address(&g) && g7.v.y == 1);
	assert(address(g8.x) == address(&g) && !g8.y);
	assert(g9.x == 3 && g9.y == 4);
}
fn void casts() @test
{
	uptr[<2>] v = { address(&g), 1 };
	float[<2>] f = (float[<2>])(uptr[<2>]){ (uptr)&g, 1 };
	assert(f == (float[<2>])v);
	float[<2>] f2 = (float[<2>])(uptr[<2>])(uptr[2]){ (uptr)&g, 1 };
	assert(f2 == (float[<2>])v);
	uint[<2>] u = (uint[<2>])(uptr[<2>]){ (uptr)&g, 1 };
	assert(u == (uint[<2>])v);
	uint128[<2>] w = (uint128[<2>])(uptr[<2>]){ (uptr)&g, 1 };
	assert(w == (uint128[<2>])v);
	bool[<2>] b = (bool[<2>])(uptr[<2>]){ (uptr)&g, 0 };
	assert(b.x && !b.y);
	bool[<2>] b2 = (bool[<2>])(int*[<2>]){ &arr[1], null };
	assert(b2.x && !b2.y);
	bool[<2>] b3 = (bool[<2>])(int*[<2>]){ &g, null };
	assert(b3.x && !b3.y);
	float[2] fa = (float[2])(float[<2>])(uptr[<2>]){ (uptr)&g, 1 };
	assert(fa[0] == f.x && fa[1] == 1);
}
fn void compare() @test
{
	uptr[<2>] v = { address(&g), 1 };
	assert((uptr[<2>]){ (uptr)&g, 1 } == v);
	assert((uptr[<2>]){ (uptr)&g, 1 } == (uptr[<2>]){ (uptr)&g, 1 });
	assert((uptr[<2>]){ (uptr)&g, 1 } != (uptr[<2>]){ (uptr)&h, 1 });
	assert((int*[<2>]){ &g, null } == (int*[<2>]){ &g, null });
	assert((int*[<2>]){ &arr[1], null } != (int*[<2>]){ &arr[2], null });
	assert(((uptr[<2>]){ (uptr)&g, 1 } + 1).x == address(&g) + 1);
	assert((-(uptr[<2>]){ (uptr)&g, 1 }).x == -address(&g));
	$assert((int[<2>]){ 1, 2 } == (int[<2>]){ 1, 2 });
}
