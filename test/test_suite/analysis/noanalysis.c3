// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;

fn void analysed()
{
	int* p = null;
	*p = 1; // #error: This would dereference a null pointer
}

fn void not_analysed() @noanalysis
{
	int* p = null;
	*p = 1;
}

<* @param [&in] p *>
fn int read(int* p) @noanalysis => *p;

fn void call_function()
{
	not_analysed();
	int* p = null;
	read(p); // #error: This value is null, but the parameter must be non-null
}

macro int skipped(int* p) @noanalysis => *p;

fn int call_macro()
{
	return skipped(null);
}

fn int error_after_macro()
{
	int i;
	skipped(&i);
	int* p = null;
	return *p;
}

fn int error_before_macro()
{
	int* p = null;
	int i = *p; // #error: This would dereference a null pointer
	return i + skipped(&i);
}

macro int nested(int* p) => skipped(p);

fn int call_nested_macro()
{
	return nested(null);
}

fn int macro_in_loop(int n)
{
	int* p = null;
	int sum;
	for (int i = 0; i < n; i++) sum += skipped(&i);
	return *p + sum;
}

<* @ensure return > 0 *>
macro int skipped_with_ensure(int* p) @noanalysis
{
	return *p;
}

<* @ensure return > 0 *>
macro int analysed_with_ensure(int* p)
{
	return *p; // #error: This would dereference a null pointer
}

fn int call_macros_with_ensure()
{
	return skipped_with_ensure(null);
}

fn int call_analysed_macro_with_ensure()
{
	return analysed_with_ensure(null);
}

struct Foo { int x; }

fn int Foo.method(&self) @noanalysis
{
	int* p = null;
	return *p;
}

alias Func = fn void();

fn void lambda()
{
	Func f = fn void() @noanalysis { int* p = null; *p = 1; };
	f();
}
