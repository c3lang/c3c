module deref_cast_global_test @test;

char[4] g @align(4) = { 1, 2, 3, 4 };
uint u = 0x01020304;
float f = 1.5;

fn void deref_addr_assign()
{
	u = 0x01020304;
	*&u = 7;
	assert(u == 7);
	*&u += 3;
	assert(u == 10);
}

fn void deref_cast_load()
{
	g = { 1, 2, 3, 4 };
	assert(*(uint*)&g == bitcast(g, uint));
	assert(*(uint*)&f == bitcast(f, uint));
	u = 0x01020304;
	assert(*(char*)&u == bitcast(u, char[4])[0]);
}

fn void deref_cast_store()
{
	*(uint*)&g = 0x0A0B0C0D;
	assert(g == bitcast(0x0A0B0C0Du, char[4]));
	u = 0;
	*(char*)&u = 0xFF;
	char[4] expected = { 0xFF, 0, 0, 0 };
	assert(u == bitcast(expected, uint));
}

faultdef DEREF_FAULT;
int? opt_global;

fn void deref_addr_optional()
{
	opt_global = DEREF_FAULT~;
	assert(@catch(*&opt_global) == DEREF_FAULT);
	opt_global = 3;
	assert((*&opt_global)!! == 3);
}
