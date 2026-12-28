// #opt: --use-stdlib=no
fn void* test1()
{
	uint? i = 0;
	if (catch i) return null;
	uint? i_next = 0;
	if (catch i_next)
	{
		if (catch gglobal) {} // #error: could not be found
		return null;
	}
	i = i_next;
	return null;
}

fn void* test2()
{
	uint? i = 0;
	if (catch i) return null;
	uint? i_next = 0;
	if (catch i_next) { { if (catch gglobal) {} return null; } } // #error: could not be found
	i = i_next;
	return null;
}

fn void* test3(bool b)
{
	uint? i = 0;
	if (catch i) return null;
	uint? i_next = 0;
	if (catch i_next) { if (b) { if (catch gglobal) {} return null; } else { return null; } } // #error: could not be found
	i = i_next;
	return null;
}

fn void* test5(bool b)
{
	uint? i = 0;
	if (catch i) return null;
	uint? i_next = 0;
	if (catch i_next) { switch (b) { default: if (catch gglobal) {} return null; } } // #error: could not be found
	i = i_next;
	return null;
}

fn void test6()
{
	int? x = 0;
	if (catch x) { Bar y = 1; } // #error: could not be found
	int z = undefined_two; // #error: could not be found
}
