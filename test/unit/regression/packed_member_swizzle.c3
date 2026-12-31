module packed_member_swizzle;

alias SimdVec = float[<4:simd>];
struct Pack @packed { char c; SimdVec v; int[<3>] w; }

fn void update() @test
{
	Pack p;
	p.v = { 1, 2, 3, 4 };
	p.v.xy += 1;
	p.v.zw *= { 2, 3 };
	p.v.x -= 4;
	p.w = { 1, 2, 3 };
	p.w.xz = 9;
	p.w.y++;
	float[<4>] v = p.v;
	int[<3>] w = p.w;
	assert(v == { -2, 3, 6, 12 });
	assert(w == { 9, 3, 9 });
}
