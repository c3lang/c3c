module optional_rethrow_defer_fault;

faultdef BAD, OTHER;

int stored;

fn int? opt(int n) => n < 0 ? BAD~ : n;
fn int? other(int n) => n < 0 ? OTHER~ : n;
fn int id(int n) => n;

fn int? rethrow_in_catch(int n)
{
	defer
	{
		int? q = opt(-1);
		stored = q ?? 9;
	}
	if (catch e = opt(id(other(n)!))) return 1;
	return 2;
}

fn void fault_in_defer_stays_in_defer() @test
{
	stored = 0;
	assert(rethrow_in_catch(1)!! == 2);
	assert(stored == 9);
	stored = 0;
	assert(@catch(rethrow_in_catch(-1)) == OTHER);
	assert(stored == 9);
}
