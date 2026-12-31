// #opt: --use-stdlib=no
// #opt: --no-entry
// Issue #3805
module test @export;

struct Foo
{
	int[3] x;
	int[] y;
}

typedef Arr = int[3];
int[3] global;

fn int[] full()
{
	int[3] a = { 1, 2, 3 };
	return a[..]; // #error: will be invalid once the function returns
}

fn int[] range()
{
	int[3] a = { 1, 2, 3 };
	return a[0..1]; // #error: will be invalid once the function returns
}

fn int[]? optional_return()
{
	int[3] a;
	return a[..]; // #error: will be invalid once the function returns
}

fn int[] param(int[3] a)
{
	return a[..]; // #error: will be invalid once the function returns
}

fn int[] field()
{
	Foo foo;
	return foo.x[..]; // #error: will be invalid once the function returns
}

fn int[] typedef_array()
{
	Arr a;
	return a[..]; // #error: will be invalid once the function returns
}

fn char* slice_ptr()
{
	char[3] a;
	return a[..].ptr; // #error: will be invalid once the function returns
}

fn int[] ok_slice(int[] a) => a[1..];
fn int[] ok_pointer(int* a) => a[:2];
fn int[] ok_array_pointer(int[3]* a) => (*a)[..];
fn int[] ok_field_slice(Foo a) => a.y[..];
fn int[] ok_field_pointer(Foo* a) => a.x[..];
fn int[] ok_global() => global[..];
fn int[2] ok_copy_param(int[3] a) => a[0:2];

fn int[] ok_static()
{
	static int[3] a;
	return a[..];
}

fn int[2] ok_copy_to_array()
{
	int[3] a;
	return a[0:2];
}

fn int[<2>] ok_copy_to_vector()
{
	int[3] a;
	return a[0:2];
}
