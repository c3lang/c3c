module switch_overloaded_eq;

typedef Mod10 = int;
fn bool Mod10.eq(self, Mod10 other) @operator(==) => (int)self % 10 == (int)other % 10;

typedef Len = String;
macro bool Len.eq(self, Len other) @operator(==) => self.len == other.len;

int calls;
fn ZString counted(ZString z) { calls++; return z; }

fn void switch_zstring_uses_overload() @test
{
	char[4] buf = "abc\0";
	calls = 0;
	switch (counted((ZString)&buf))
	{
		case "x": unreachable();
		case "abc": break;
		default: unreachable();
	}
	assert(calls == 1);
}

fn void switch_typedef_int_uses_overload() @test
{
	switch ((Mod10)13)
	{
		case (Mod10)1: unreachable();
		case (Mod10)3: break;
		default: unreachable();
	}
}

fn void switch_macro_overload() @test
{
	switch ((Len)"abc")
	{
		case (Len)"xy": unreachable();
		case (Len)"xyz": break;
		default: unreachable();
	}
}

fn void switch_overload_nextcase() @test
{
	char[4] abc = "abc\0";
	char[4] def = "def\0";
	int hits;
	switch ((ZString)&abc)
	{
		case "def":
			hits++;
		case "abc":
			hits += 10;
			nextcase (ZString)&def;
		default: unreachable();
	}
	assert(hits == 11);
	switch ((ZString)&abc)
	{
		case "def":
			hits++;
		case "abc":
			hits += 10;
			nextcase "def";
		default: unreachable();
	}
	assert(hits == 22);
}

fn void switch_overload_nextcase_keeps_decl() @test
{
	char[4] abc = "abc\0";
	int hits;
	switch (ZString y = (ZString)&abc)
	{
		case "def":
			assert(y == "abc");
			hits++;
		case "abc":
			hits += 10;
			nextcase "def";
		default: unreachable();
	}
	assert(hits == 11);
}

struct Pair
{
	int a;
	int b;
}
fn bool Pair.eq(&self, Pair other) @operator(==) => self.a == other.a;

fn void switch_struct_uses_overload() @test
{
	int hits;
	switch ((Pair){ 1, 2 })
	{
		case { 2, 2 }: unreachable();
		case { 1, 5 }:
			hits++;
			nextcase { 3, 0 };
		case { 3, 9 }:
			hits += 10;
		default: unreachable();
	}
	assert(hits == 11);
}
