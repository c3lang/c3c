// #opt: --use-stdlib=no
// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;
int gx;
int*? gop;

fn int? get() => 1;

macro @once(; @body()) { @body(); }
macro @maybe(bool b; @body()) { if (b) @body(); }
macro @with(int* p; @body(int* it)) { @body(p); }
macro @times(int n; @body(int i))
{
	for (int i = 0; i < n; i++) @body(i);
}
macro @twice(; @body())
{
	@body();
	@body();
}
macro @nested(; @body())
{
	@once() { @body(); };
}
macro @deferred(; @body())
{
	defer gx++;
	@body();
}

fn void null_in_body()
{
	int* p = null;
	@once() { *p = 1; }; // #error: would dereference a null pointer
}

fn void null_set_in_body()
{
	int* p = &gx;
	@once() { p = null; };
	*p = 1; // #error: would dereference a null pointer
}

fn void null_in_nested_body()
{
	int* p = null;
	@nested() { *p = 1; }; // #error: would dereference a null pointer
}

fn void null_after_return_in_body(bool b)
{
	int* p = null;
	@once() { if (b) return; };
	*p = 1; // #error: would dereference a null pointer
}

fn void null_in_repeated_body()
{
	int* p = null;
	@twice() { *p = 1; }; // #error: would dereference a null pointer
}

fn void null_in_body_with_defer()
{
	int* p = null;
	@deferred() { *p = 1; }; // #error: would dereference a null pointer
}

fn int* local_returned_from_body()
{
	int x;
	int* p = &x;
	@once() { return p; }; // #error: pointer to a local variable
}

<* doc *>
fn void param_in_body(int* p)
{
	@once() { *p = 1; }; // #error: may dereference a null pointer
}

fn void set_in_body()
{
	int* p = null;
	@once() { p = &gx; };
	*p = 1;
}

fn void maybe_set_in_body(bool b)
{
	int* p = null;
	@maybe(b) { p = &gx; };
	if (p) *p = 1;
}

fn void maybe_null_in_body(bool b)
{
	int* p = &gx;
	@maybe(b) { p = null; };
	*p = 1;
}

fn void body_in_loop()
{
	int* p = null;
	@times(3; int i)
	{
		if (i > 0) *p = 1;
		p = &gx;
	};
}

fn void set_in_repeated_body()
{
	int* p = null;
	@twice()
	{
		if (p) *p = 1;
		p = &gx;
	};
	*p = 1;
}

fn void body_param_set()
{
	@with(null; int* it)
	{
		it = &gx;
		*it = 1;
	};
}

fn void body_param_as_index(int[] a)
{
	@times(3; int i) { a[i] = 1; };
}

fn void return_in_body()
{
	int* p = null;
	@once()
	{
		p = &gx;
		return;
	};
	*p = 1;
}

fn int? rethrow_in_body()
{
	int* p = null;
	@once()
	{
		gx = get()!;
		p = &gx;
	};
	*p = 1;
	return 1;
}

<* doc *>
fn void param_checked_in_body(int* p)
{
	@once() { if (!p) return; };
	*p = 1;
}

fn void escape_cleared_in_body()
{
	int x;
	gop = &x;
	@once() { gop = null; };
}

fn void break_in_body()
{
	while (true)
	{
		int* p = null;
		@once()
		{
			if (gx) break;
			p = &gx;
		};
		*p = 1;
	}
}

macro int optional_param(int* p, int n = ...)
{
	$if $defined(n):
		return *p + n;
	$else
		return *p; // #error: would dereference a null pointer
	$endif
}
fn int optional_param_left_out() { return optional_param(null); }
fn int optional_param_used() { return optional_param(&gx) + optional_param(&gx, 2); }
