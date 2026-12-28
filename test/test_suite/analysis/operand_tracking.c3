// #opt: --use-stdlib=no
// #opt: --warn-deadcode=no
// #opt: --warn-bugs=error
module test @export;

struct Foo { int* p; int a; }
struct Bar { inline Foo foo; int b; }
enum Abc { X, Y }

fn void takes(int a, int* p = null) {}
fn void takes_foo(Foo f) {}

fn void default_arg()
{
	int* p = null;
	takes(1);
	*p = 1; // #error: would dereference a null pointer
}

fn void int_to_float()
{
	int* p = null;
	float f = *p; // #error: would dereference a null pointer
}

fn void float_to_int()
{
	float* p = null;
	int i = (int)*p; // #error: would dereference a null pointer
}

fn void ptr_to_int()
{
	int** p = null;
	iptr i = (iptr)*p; // #error: would dereference a null pointer
}

fn void int_to_ptr()
{
	iptr* p = null;
	void* q = (void*)*p; // #error: would dereference a null pointer
}

fn void enum_from_ordinal()
{
	int* p = null;
	Abc a = Abc::from_ordinal(*p); // #error: would dereference a null pointer
}

fn void scalar_to_vector()
{
	int* p = null;
	int[<2>] v = *p; // #error: would dereference a null pointer
}

fn void array_to_vector()
{
	int[2]* p = null;
	int[<2>] v = *p; // #error: would dereference a null pointer
}

fn void vector_to_array()
{
	int[<2>]* p = null;
	int[2] v = *p; // #error: would dereference a null pointer
}

fn void slice_to_array(int[] s)
{
	int k = -1;
	int[2] v = s[k..][:2]; // #error: always negative
}

fn void struct_to_inline()
{
	Bar* p = null;
	takes_foo(*p); // #error: would dereference a null pointer
}

fn void initializer_list()
{
	int* p = null;
	int[2] a = { 1, *p }; // #error: would dereference a null pointer
}

fn void struct_initializer_list()
{
	int* p = null;
	Foo f = { p, *p }; // #error: would dereference a null pointer
}

fn void designated_initializer()
{
	int* p = null;
	Foo f = { .a = *p }; // #error: would dereference a null pointer
}

fn void designated_splat()
{
	Foo* p = null;
	Foo f = { ...*p, .a = 1 }; // #error: would dereference a null pointer
}

fn void slice_assign(int n)
{
	int* p = null;
	p[:n] = 0; // #error: would slice a null pointer
}

fn void slice_assign_value(int[] t)
{
	int* p = null;
	t[..] = *p; // #error: would dereference a null pointer
}

fn void slice_copy_to(int n, int[] t)
{
	int* p = null;
	p[:n] = t[:n]; // #error: would slice a null pointer
}

fn void slice_copy_from(int n, int[] t)
{
	int* p = null;
	t[:n] = p[:n]; // #error: would slice a null pointer
}

fn void unknown_uint_len(uint n)
{
	int* p = null;
	p[:n] = 1; // #error: would slice a null pointer
}

fn void truncated_len(long n)
{
	int* p = null;
	if (n <= 0) return;
	int k = (int)n;
	p[:k] = 1; // #error: would slice a null pointer
}

fn void ok_zero_uint_len()
{
	int* p = null;
	uint n = 0;
	p[:n] = 1;
}

fn void ok_zero_char_len()
{
	int* p = null;
	char n = 0;
	p[:n] = 1;
}

fn void ok_zero_truncated_len()
{
	int* p = null;
	int[] t;
	p[:(int)t.len] = t[..];
}

fn void ok_address_in_list()
{
	int x;
	int* p = null;
	int**[1] a = { &p };
	*a[0] = &x;
	*p = 1;
}

fn void ok_assign_in_list()
{
	int x;
	int* p = null;
	int*[1] a = { p = &x };
	*p = 1;
}

int* g;

fn void ok_escape_cleared_by_slice_assign()
{
	int x;
	g = &x;
	((int**)&g)[:1] = null;
}

fn void escape_not_cleared()
{
	int x;
	g = &x; // #error: still held when the function returns
	int[1] a = { 1 };
}
