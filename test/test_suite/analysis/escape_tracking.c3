// #opt: --use-stdlib=no
// #opt: --warn-deadcode=no
// #opt: --warn-bugs=error
module test @export;
extern fn bool flag();
extern fn void tick();
struct Foo { int a; Bar b; }
struct Bar { int c; }
int g_int;
int* g;
Foo* g_foo;

fn int* bad_copy()
{
	int x;
	int* p = &x;
	return p; // #error: will be invalid
}

fn int* bad_assigned()
{
	int x;
	int* p;
	p = &x;
	return p; // #error: will be invalid
}

fn int* bad_chain()
{
	int x;
	int* p = &x;
	int* q = p;
	return q; // #error: will be invalid
}

fn int* bad_field()
{
	Foo f;
	int* p = &f.b.c;
	return p; // #error: will be invalid
}

fn int* bad_param(int v)
{
	int* p = &v;
	return p; // #error: will be invalid
}

fn int* bad_both_branches()
{
	int x;
	int y;
	int* p;
	if (flag())
	{
		p = &x;
	}
	else
	{
		p = &y;
	}
	return p; // #error: will be invalid
}

fn int* bad_in_branch()
{
	int x;
	int* p = &x;
	if (flag()) return p; // #error: will be invalid
	return null;
}

fn void* bad_cast()
{
	int x;
	int* p = &x;
	return (void*)p; // #error: will be invalid
}

fn int* bad_temp()
{
	int* p = &&1;
	return p; // #error: will be invalid
}

fn int* bad_in_loop()
{
	int x;
	int* p = &x;
	while (flag())
	{
		if (flag()) return p; // #error: will be invalid
	}
	return null;
}

fn int* ok_one_branch()
{
	int x;
	int* p = &g_int;
	if (flag()) p = &x;
	return p;
}

fn int* ok_reassigned()
{
	int x;
	int* p = &x;
	p = &g_int;
	return p;
}

fn int* ok_through_pointer(Foo* f)
{
	int* p = &f.b.c;
	return p;
}

fn int* ok_static()
{
	static int s;
	int* p = &s;
	return p;
}

fn int* ok_address_taken()
{
	int x;
	int* p = &x;
	int** pp = &p;
	*pp = &g_int;
	return p;
}

fn int* ok_loop_reassigned()
{
	int x;
	int* p = &x;
	while (flag()) p = &g_int;
	return p;
}

fn void bad_global()
{
	int x;
	g = &x; // #error: still held
}

fn void bad_global_copy()
{
	int x;
	int* p = &x;
	g = p; // #error: still held
	return;
}

fn void bad_global_twice_returns(bool b)
{
	int x;
	g = &x; // #error: still held
	if (b) return;
	return;
}

fn void bad_static_local()
{
	static int* keep;
	int x;
	keep = &x; // #error: still held
}

fn void bad_global_after_local_store()
{
	int x;
	Foo f;
	g = &x; // #error: still held
	f.a = 1;
}

fn void bad_global_location(bool b)
{
	int x;
	int y;
	g = &x; // #error: still held
	if (b)
	{
		g = &y;
		tick();
		return;
	}
}

fn void bad_global_location_dead()
{
	int x;
	int y;
	g = &x; // #error: still held
	if (false) g = &y;
}

fn void ok_global_restored()
{
	int x;
	int* old = g;
	g = &x;
	g = old;
}

fn void ok_global_call()
{
	int x;
	g = &x;
	tick();
}

fn void ok_global_store_through_pointer(int** pp)
{
	int x;
	g = &x;
	*pp = null;
}

fn void ok_global_defer()
{
	int x;
	g = &x;
	defer g = null;
	return;
}

fn void ok_global_one_branch()
{
	int x;
	if (flag()) g = &x;
}

fn void ok_global_heap(int* heap)
{
	g = heap;
}

fn void ok_global_restored_in_loop()
{
	int x;
	while (flag())
	{
		g = &x;
		g = null;
	}
}

fn void marker()
{
	bool zz = false;
	assert(zz); // #error: always false
}
