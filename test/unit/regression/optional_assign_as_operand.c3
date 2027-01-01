module optional_assign_as_operand;

faultdef BAD;

fn int? opt(int n) => n < 0 ? BAD~ : n;

fn int assign_else(int n)
{
	int? a = 1;
	return (a = opt(n)) ?? 50;
}

fn int assign_try(int n)
{
	int? a = 1;
	if (try x = (a = opt(n))) return x;
	return 70;
}

fn void assign_in_else() @test
{
	assert(assign_else(3) == 3);
	int val = assign_else(-1);
	assert(val == 50, "Was %s", val);
}

fn void assign_in_try() @test
{
	assert(assign_try(3) == 3);
	int val = assign_try(-1);
	assert(val == 70, "Was %s", val);
}
