module vector_inc_dec @test;

fn void int_vector_inc_dec()
{
	int[<3>] a = { 1, 2, 3 };
	int[<3>] b = a++;
	assert(b == { 1, 2, 3 } && a == { 2, 3, 4 });
	assert(++a == { 3, 4, 5 });
	assert(a-- == { 3, 4, 5 });
	assert(--a == { 1, 2, 3 });
	assert(a == { 1, 2, 3 });
}

fn void int_vector_inc_dec_wrap()
{
	char[<2>] c = { 255, 0 };
	c++;
	assert(c == { 0, 1 });
	c--;
	c--;
	assert(c == { 254, 255 });
	int[<2>] q = { int::max, int::min };
	q++;
	assert(q == { int::min, int::min + 1 });
	ulong[<2>] u = { 0, ulong::max };
	u--;
	assert(u == { ulong::max, ulong::max - 1 });
}

fn void int_vector_inc_dec_lvalues()
{
	int[<4>] v = { 1, 2, 3, 4 };
	v[1]++;
	--v.w;
	assert(v == { 1, 3, 3, 3 });
	v.xy++;
	assert(v == { 2, 4, 3, 3 });
	assert(--v.zx == { 2, 1 });
	assert(v == { 1, 4, 2, 3 });
	int[<4>]* pv = &v;
	(*pv)++;
	assert(v == { 2, 5, 3, 4 });
	int[<2>][2] arr = { { 1, 2 }, { 3, 4 } };
	arr[1]--;
	assert(arr[1] == { 2, 3 } && arr[0] == { 1, 2 });
}

fn void float_vector_inc_dec()
{
	float[<2>] f = { 1.5, -0.5 };
	assert(f++ == { 1.5, -0.5 });
	assert(f == { 2.5, 0.5 });
	assert(--f == { 1.5, -0.5 });
	assert(++f == { 2.5, 0.5 });
	assert(f-- == { 2.5, 0.5 });
	assert(f == { 1.5, -0.5 });
	double[<3>] d = { 0, 1, 2 };
	d--;
	assert(d == { -1, 0, 1 });
	d.yz++;
	assert(d == { -1, 1, 2 });
	float16[<2>] h = { 1, 2 };
	h++;
	assert(h == { 2, 3 });
}

fn void pointer_vector_diff()
{
	int[8] arr;
	int*[<2>] p1 = { &arr[1], &arr[7] };
	int*[<2>] p2 = { &arr[3], &arr[0] };
	sz[<2>] diff = p1 - p2;
	assert(diff == { -2, 7 });
	assert(p2 - p1 == { 2, -7 });
	assert(p1 - p1 == { 0, 0 });
	long[<2>][4] big;
	long[<2>]*[<2>] b1 = { &big[3], &big[1] };
	long[<2>]*[<2>] b2 = { &big[0], &big[2] };
	assert(b1 - b2 == { 3, -1 });
	char[8] bytes;
	void*[<2>] v1 = { &bytes[5], &bytes[2] };
	void*[<2>] v2 = { &bytes[1], &bytes[6] };
	assert(v1 - v2 == { 4, -4 });
}

fn void void_pointer_arithmetic()
{
	char[8] bytes;
	void*[<2>] start = { &bytes[1], &bytes[4] };
	void*[<2>] v = start;
	v++;
	++v;
	v--;
	assert(v - start == { 1, 1 });
	v += 2;
	v -= 1;
	assert(v - start == { 2, 2 });
	int[<2>] offsets = { 1, 2 };
	assert((v + offsets) - start == { 3, 4 });
	assert((v - offsets) - start == { 1, 0 });
}
