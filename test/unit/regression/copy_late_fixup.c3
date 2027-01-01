module copy_late_fixup_test;

faultdef BAD;
enum Kind : int { AA, BB, CC, DD }

int got;
int calls;

<* @require b.len > 0 *>
fn int count(int a, int... b) => a + (int)b.len;

<* @require a > 0, b.len < 6 *>
fn int sum(int a, int... b)
{
	foreach (x : b) a += x;
	return a;
}

fn int? opt(int n) => n < 0 ? BAD~ : n;

macro @inc(int #a) => #a + 1;
macro @twice(#a) => #a * 10 + #a;

fn void vararg_contract_in_expr_param() @test
{
	assert(@inc(count(2, 1, 2)) == 5);
	assert(@inc(sum(2, 1, 2)) == 6);
	assert(@twice(sum(2, 1, 2)) == 55);
}

fn void vararg_contract_nested_in_expr_param() @test
{
	assert(@inc(sum(1, count(2, 1, 2), 7)) == 13);
	assert(@inc(@inc(count(2, 1, 2))) == 6);
}

fn int? vararg_contract_exits(int n)
{
	defer got = @inc(sum(n + 10, n, 2));
	if (n == 1) return 1;
	int a = opt(n - 1)!;
	return a;
}

fn void vararg_contract_in_defer() @test
{
	assert(@catch(vararg_contract_exits(0)) == BAD);
	assert(got == 13);
	assert(vararg_contract_exits(1)!! == 1);
	assert(got == 15);
	assert(vararg_contract_exits(2)!! == 1);
	assert(got == 17);
}

macro int loops(int n)
{
	int sum;
	for OUT: (int i = 0; i < 4; i++)
	{
		for (int j = 0; j < 4; j++)
		{
			sum += i * j + 1;
			if (j == n) continue OUT;
			if (i * j == 6) break OUT;
		}
	}
	int[3] a = { 4, 5, 6 };
	foreach (i, x : a)
	{
		if (i == n) continue;
		sum += x;
	}
	while (sum > 40) sum -= 7;
	return sum;
}

macro int switches(int n)
{
	int res;
	switch OUT: (n)
	{
		case 0:
			res += 1;
			switch (n + 1)
			{
				case 1: res += 10; nextcase OUT: 2;
				default: res += 20;
			}
		case 1:
			res += 100;
			nextcase 3;
		case 2:
			res += 1000;
			nextcase;
		case 3:
			res += 10000;
		default:
			res += 100000;
	}
	return res;
}

macro int exits(int n)
{
	int y = n;
	defer y = 0;
	if (n == 0) return 3;
	defer { y++; calls++; }
	if (try x = opt(n - 2)) y += x + 50;
	if (catch opt(n - 3)) return y;
	for (int i = 0; i < 3; i++)
	{
		defer y += 10;
		if (i == n - 3) break;
	}
	return y;
}

macro int all(int n) => loops(n) + switches(n) + exits(n);

fn int? copied_in_defer(int n)
{
	defer got = all(n);
	if (n == 3) return 1;
	int a = opt(n - 1)!;
	if (n == 2) return BAD~;
	return a;
}

fn void control_flow_copied_in_defer() @test
{
	assert(loops(1) == 24 && loops(9) == 38);
	assert(switches(0) == 11011 && switches(1) == 10100 && switches(7) == 100000);
	for (int n = 0; n < 6; n++)
	{
		int expected = all(n);
		got = -1;
		(void)copied_in_defer(n);
		assert(got == expected, "Was %s for %s, expected %s", got, n, expected);
		assert(@inc(all(n)) == expected + 1);
		assert(@twice(all(n)) == expected * 11);
	}
}

macro int counted(int n)
{
	defer
	{
		static int count;
		count++;
		got = count;
	}
	if (n == 0) return 1;
	if (n == 1) return 2;
	return 3;
}

fn Kind to_kind(int n) => (Kind)counted(n);

fn void static_shared_in_enum_cast() @test
{
	assert(to_kind(0) == BB && got == 1);
	assert(to_kind(1) == CC && got == 2);
	assert(to_kind(0) == BB && got == 3);
	assert(to_kind(2) == DD && got == 4);
}
