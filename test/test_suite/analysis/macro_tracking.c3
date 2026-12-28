// #opt: --use-stdlib=no
// #opt: --warn-deadcode=no
// #opt: --warn-bugs=error
module test @export;
extern fn int* get();
extern fn bool flag();

macro int* @null_ptr() => null;
macro int* @pick(bool b, int* p)
{
	if (b) return p;
	return null;
}
macro int* @first_or(int* p, int* q)
{
	if (p) return p;
	return q;
}
macro int @deref_null(int* p) => *p; // #error: would dereference a null pointer
macro void @set_null(int* p) { *p = 1; } // #error: would dereference a null pointer
macro int @deref(int* p) => *p;
macro int @twice(x) => x + x;
macro void @assert_false() { bool b = false; assert(b); } // #error: always false
macro int @outer_null() => @deref_inner(null);
macro int @deref_inner(int* p) => *p; // #error: would dereference a null pointer

fn int null_returned()
{
	int* p = @null_ptr();
	return *p; // #error: would dereference a null pointer
}

fn int null_argument()
{
	int* p = null;
	return @deref_null(p);
}

fn void null_literal_argument()
{
	@set_null(null);
}

fn int nested_null()
{
	return @outer_null();
}

fn void assert_in_macro()
{
	@assert_false();
}

fn int maybe_null_returned(bool b, int* q)
{
	int* p = @pick(b, q);
	return *p;
}

fn int ok_checked_after(bool b, int* q)
{
	int* p = @pick(b, q);
	if (!p) return 0;
	return *p;
}

fn int ok_valid_argument()
{
	int x;
	return @deref(&x);
}

fn int ok_join_non_null()
{
	int x;
	int* p = @first_or(get(), &x);
	return *p;
}

fn int ok_integer_macro(int k)
{
	return @twice(k);
}

fn int analysed_after_macro()
{
	bool b = false;
	int t = @twice(2);
	assert(b); // #error: always false
	return t;
}
