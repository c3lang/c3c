// #safe: yes
// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;
import std::io;
struct Foo { int x; }
int glob = 1;
faultdef BAD;
fn int? maybe() => glob ? 1 : BAD~;
fn void? check(int* p) { if (!p) return BAD~; }
fn bool ready() => glob == 1;
macro void? own_rethrow() { maybe()!; }
macro void own_return() { if (glob == 3) return; glob = 2; }
macro void unwraps() { maybe()!!; }
macro void asserts() { assert(glob == 1); }
macro void stops() { if (!ready()) abort("x"); }
macro void @use(#x) { int y = #x; }
macro void @nested(#x) { @use(#x); }
macro void @run(; @body()) { @body(); }
macro void @run_twice(; @body()) { @run() { @body(); }; }
macro void? @check(p) { if (!p) return BAD~; }
macro int? rethrow_after_value() { int x = maybe()!; if (glob == 9) return x; return 2; }

<* doc *>
fn int e_printn(int* p)
{
	io::printn("x");
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_printn_int(int* p, int v)
{
	io::printn(v);
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_printn_struct(int* p, Foo f)
{
	io::printn(f);
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_fprintn(int* p)
{
	(void)io::fprintn(io::stdout(), "x");
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_eprintn(int* p)
{
	io::eprintn("x");
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_printfn(int* p)
{
	io::printfn("x %d", 1);
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_own_rethrow(int* p)
{
	(void)own_rethrow();
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_own_return(int* p)
{
	own_return();
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_value(int* p)
{
	int v = rethrow_after_value() ?? 3;
	return *p + v; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_body(int* p)
{
	@run() { glob = 2; };
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_loop(int* p, int n)
{
	for (int i = 0; i < n; i++) { io::printn(i); }
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_index(int[] a, int i)
{
	io::printn("x");
	return a[i]; // #error: This index may be negative
}

<* doc *>
fn void e_assert(int i)
{
	io::printn("x");
	assert(i > 0); // #error: This assertion may fail
}

<* doc *>
fn int? ok_rethrow(int* p)
{
	own_rethrow()!;
	return *p;
}

<* doc *>
fn int ok_unwraps(int* p)
{
	unwraps();
	return *p;
}

<* doc *>
fn int ok_asserts(int* p)
{
	asserts();
	return *p;
}

<* doc *>
fn int ok_stops(int* p)
{
	stops();
	return *p;
}

<* doc *>
fn int? ok_expr(int* p)
{
	@use(maybe()!);
	return *p;
}

<* doc *>
fn int? ok_expr_nested(int* p)
{
	@nested(maybe()!);
	return *p;
}

<* doc *>
fn int ok_body_return(int* p)
{
	@run() { if (!ready()) return 1; };
	return *p;
}

<* doc *>
fn int ok_body_return_nested(int* p)
{
	@run_twice() { if (!ready()) return 1; };
	return *p;
}

<* doc *>
fn int ok_body_break(int* p)
{
	while (glob < 9) { @run() { if (!ready()) break; }; glob += *p; }
	return 1;
}

<* doc *>
fn int? ok_check(int* p)
{
	@check(p)!;
	return *p;
}

<* doc *>
fn int ok_exit_before(int* p)
{
	if (!ready()) return 1;
	io::printn("x");
	return *p;
}

<* doc *>
fn int ok_exit_after(int* p)
{
	io::printn("x");
	if (!ready()) return 1;
	return *p;
}

<* doc *>
fn int? ok_rethrow_print(int* p)
{
	io::fprintn(io::stdout(), "x")!;
	return *p;
}

fn void certain()
{
	int* p;
	io::printn("x");
	*p = 1; // #error: This would dereference a null pointer
}

macro void needs_valid(Foo* foo)
{
	if (!foo) return;
	foo.x = 1;
}

<* doc *>
fn int ok_tested_in_macro(Foo* foo)
{
	needs_valid(foo);
	return foo.x;
}

<* @require valid(foo) *>
macro void has_contract(Foo* foo)
{
}

fn bool valid(Foo* foo) => foo && foo.x;

<* doc *>
fn int ok_tested_in_macro_contract(Foo* foo)
{
	has_contract(foo);
	return foo.x;
}

macro void takes_char(char c)
{
	if (c > 3) return;
	glob = 2;
}

<* doc *>
fn int e_cast_tested_in_macro(int i, int[] a)
{
	takes_char((char)i);
	return a[i]; // #error: This index may be negative
}

<* doc *>
fn int ok_tested_in_macro_after_many_macros(Foo* foo)
{
	io::printn("x");
	io::printn("x");
	io::printn("x");
	io::printn("x");
	io::printn("x");
	io::printn("x");
	io::printn("x");
	io::printn("x");
	needs_valid(foo);
	return foo.x;
}

macro void unreachable_unless_ready()
{
	if (!ready()) unreachable();
}

<* doc *>
fn int ok_unreachable(int* p)
{
	unreachable_unless_ready();
	return *p;
}

macro void takes_address(Foo* foo)
{
	Foo** pointer = &foo;
	if (!foo) return;
	(*pointer).x = 1;
}

<* doc *>
fn int ok_macro_takes_address(Foo* foo)
{
	takes_address(foo);
	return foo.x;
}

macro void hangs_unless_ready()
{
	if (!ready()) { while (true) {} }
}

<* doc *>
fn int ok_infinite_loop_in_macro(int* p)
{
	hangs_unless_ready();
	return *p;
}

<* doc *>
fn int ok_infinite_loop(int* p)
{
	if (!ready()) { while (true) {} }
	return *p;
}

macro void breaks_own_loop()
{
	for (int i = 0; i < 3; i++)
	{
		if (glob == i) break;
	}
}

<* doc *>
fn int e_macro_breaks_own_loop(int* p)
{
	breaks_own_loop();
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_continue_in_loop(int* p, int n)
{
	for (int i = 0; i < n; i++)
	{
		if (i == 3) continue;
		glob++;
	}
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_break_in_switch(int* p, int n)
{
	switch (n)
	{
		case 1:
			if (ready()) break;
			glob = 2;
		default:
			glob = 3;
	}
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int ok_return_in_loop(int* p)
{
	while (true)
	{
		if (glob == 7) return 1;
		if (glob == 8) break;
	}
	return *p;
}

<* doc *>
fn int ok_continue_outer_loop(int* p, int n)
{
	for OUTER: (int i = 0; i < n; i++)
	{
		while (true)
		{
			if (!ready()) continue OUTER;
			break;
		}
		glob += *p;
	}
	return 1;
}

macro int loops_until_ready()
{
	while (true)
	{
		if (ready()) return 1;
		glob++;
	}
}

<* doc *>
fn int e_macro_returns_from_infinite_loop(int* p)
{
	loops_until_ready();
	return *p; // #error: This may dereference a null pointer
}

fn int? checked(int* p)
{
	if (!p) return BAD~;
	return 1;
}

<* doc *>
fn int? ok_else_fault(int* p)
{
	return (checked(p) ?? BAD~) + *p;
}

<* doc *>
fn int? ok_ternary_fault(int* p)
{
	return (ready() ? 1 : BAD~) + *p;
}

<* doc *>
fn int e_after_ternary_fault(int* p)
{
	int? x = ready() ? 1 : BAD~;
	return *p; // #error: This may dereference a null pointer
}
