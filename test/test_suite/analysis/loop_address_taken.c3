// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;

extern fn bool more();
extern fn void set(int** p, int* v);
extern fn void set_int(int* p);

fn void copied_before_address_taken(int* v)
{
	int* a = null;
	int* b = null;
	while (more())
	{
		if (b != null) *b = 1;
		b = a;
		set(&a, v);
	}
	assert(b != null);
	*b = 2;
}

fn void unconditional_loop(int* v)
{
	int* a = null;
	int* b = null;
	do
	{
		b = a;
		set(&a, v);
	} while (more());
	assert(b != null);
}

fn void nested_loops(int* v)
{
	int* a = null;
	int* b = null;
	while (more())
	{
		while (more())
		{
			b = a;
			set(&a, v);
		}
	}
	assert(b != null);
}

fn int negative_index(int[] array)
{
	int a = -1;
	int b = -1;
	while (more())
	{
		if (b >= 0) return array[b];
		b = a;
		set_int(&a);
	}
	assert(b >= 0);
	return array[b];
}

fn int* returned_local(int* v)
{
	int x;
	int* a = &x;
	int* b = &x;
	while (more())
	{
		if (b != &x) return b;
		b = a;
		set(&a, v);
	}
	return v;
}

fn void still_null(int* v)
{
	int* a = null;
	int* b = null;
	while (more())
	{
		set(&a, v);
	}
	*b = 2; // #error: This would dereference a null pointer
}
