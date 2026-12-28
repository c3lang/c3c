module optional_array_pointer_diff;

faultdef NOT_FOUND;

fn int[4]? get_array(bool fail)
{
	if (fail) return NOT_FOUND~;
	return { 1, 2, 3, 4 };
}

fn void pointer_diff() @test
{
	int[4]? a = get_array(true);
	assert(((&a[2] - &a[0]) ?? 77) == 77);
	int[4]? b = get_array(false);
	assert(((&b[2] - &b[0]) ?? 77) == 2);
}
