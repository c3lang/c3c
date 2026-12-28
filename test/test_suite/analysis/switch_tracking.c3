// #opt: --use-stdlib=no
// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;

enum Kind { ONE, TWO, THREE }
struct Pair { int a; int b; }
fn bool Pair.eq(self, Pair o) @operator(==) => self.a == o.a;
int gx;
int*? gop;

macro void store(int* p, int v)
{
	switch
	{
		case p == null: gx = v;
		default: *p = v;
	}
}
macro int pick(int n, int* p)
{
	switch (n)
	{
		case 0: return 0;
		default: return *p;
	}
}
<* @require p != null *>
fn void need(int* p) {}

fn void null_in_case(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: *p = 1; // #error: would dereference a null pointer
		default: break;
	}
}

fn void null_after_switch(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: gx = 1;
		case 2: gx = 2;
		default: gx = 3;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void null_set_in_all_cases(int n)
{
	int* p = &gx;
	switch (n)
	{
		case 1: p = null;
		case 2: p = null;
		default: p = null;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void null_after_case_returns(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: return;
		default: gx = 1;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void null_without_condition(bool b)
{
	int* p = null;
	switch
	{
		case b: gx = 1;
		default: *p = 1; // #error: would dereference a null pointer
	}
}

fn int* local_returned(int n)
{
	int x;
	switch (n)
	{
		case 1: return &gx;
		default:
			int* q = &x;
			return q; // #error: pointer to a local variable
	}
}

fn void null_in_shared_case(Kind k)
{
	int* p = null;
	switch (k)
	{
		case ONE:
		case TWO: *p = 1; // #error: would dereference a null pointer
		case THREE: gx = 1;
	}
}

fn void null_in_range(int n)
{
	int* p = null;
	switch (n)
	{
		case 1..5: *p = 1; // #error: would dereference a null pointer
		default: break;
	}
}

fn void null_in_second_range(int n)
{
	int* p = null;
	switch (n)
	{
		case -5..-1: gx = 1;
		case 0..9: *p = 1; // #error: would dereference a null pointer
		default: gx = 1;
	}
}

fn void null_in_matching_case()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 0: *p = 1; // #error: would dereference a null pointer
		default: gx = 1;
	}
}

fn void null_in_matching_shared_case()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 0:
		case 1: *p = 1; // #error: would dereference a null pointer
		default: gx = 1;
	}
}

fn void null_after_matching_case()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 0: gx = 1;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void null_after_break_in_loop(int n)
{
	for (int i = 0; i < n; i++)
	{
		int* p = null;
		switch (i)
		{
			case 1: continue;
			case 2: break;
			default: gx = 1;
		}
		*p = 1; // #error: would dereference a null pointer
	}
}

<* doc *>
fn void param_after_switch(int* p, int n)
{
	switch (n)
	{
		case 1: gx = 1;
		default: gx = 2;
	}
	*p = 1; // #error: may dereference a null pointer
}

<* doc *>
fn void param_after_break(int* p, int n)
{
	switch (n)
	{
		case 1: gx = 1; break;
		default: gx = 2;
	}
	*p = 1; // #error: may dereference a null pointer
}

<* doc *>
fn void param_after_enum_switch(int* p, Kind k)
{
	switch (k)
	{
		case ONE: gx = 1; break;
		case TWO: gx = 2; break;
		case THREE: gx = 3;
	}
	*p = 1; // #error: may dereference a null pointer
}

fn void set_or_returned(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: p = &gx;
		default: return;
	}
	*p = 1;
}

fn void set_in_all_cases(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: p = &gx;
		case 2: p = &gx;
		default: p = &gx;
	}
	*p = 1;
}

fn void set_before_break(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: p = &gx; break;
		default: p = &gx; break;
	}
	*p = 1;
}

fn void set_in_one_case(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: p = &gx;
		default: gx = 1;
	}
	if (p) *p = 1;
}

fn void set_without_default(int n)
{
	int* p = null;
	switch (n)
	{
		case 1:
		case 2: p = &gx;
	}
	if (n == 1) *p = 1;
}

fn void default_in_front(int n)
{
	int* p = null;
	switch (n)
	{
		default: p = &gx;
		case 1: return;
	}
	*p = 1;
}

fn void overloaded_equals(Pair q)
{
	int* p = null;
	switch (q)
	{
		case (Pair){ 1, 2 }: p = &gx;
		default: return;
	}
	*p = 1;
}

fn void switch_on_typeid(typeid t)
{
	int* p = null;
	switch (t)
	{
		case int: p = &gx;
		default: return;
	}
	*p = 1;
}

fn void switch_on_string(String s)
{
	int* p = null;
	switch (s)
	{
		case "a": p = &gx;
		case "b": p = &gx;
		default: return;
	}
	*p = 1;
}

fn void escape_cleared(int n)
{
	int x;
	gop = &x;
	switch (n)
	{
		case 1: gop = null;
		default: gop = null;
	}
}

fn void nested_switch(int n)
{
	int* p = null;
	switch (n)
	{
		case 1:
			switch (gx)
			{
				case 1: p = &gx;
				default: return;
			}
		default: p = &gx;
	}
	*p = 1;
}

fn void break_in_loop(int n)
{
	int* p = null;
	while (true)
	{
		switch (n)
		{
			case 1: p = &gx; break;
			default: return;
		}
		*p = 1;
	}
}

fn void empty_cases(int n)
{
	switch (n)
	{
		case 1:
	}
	switch (n)
	{
		default:
	}
}

<* doc *>
fn void param_in_guarded_case(int* p, int n)
{
	switch (n)
	{
		case 1: *p = 1;
		default: return;
	}
}

<* doc *>
fn void param_checked_in_case(int* p)
{
	switch
	{
		case p == null: return;
		default: gx = 1;
	}
	*p = 1;
}

<* doc *>
fn void param_checked_by_default(int* p)
{
	switch
	{
		case !p: gx = 1;
		default: *p = 1;
	}
}

<* doc *>
fn void param_after_case_returns(int* p, int n)
{
	switch (n)
	{
		case 1: return;
		default: gx = 2; break;
	}
	*p = 1;
}

fn void case_never_true()
{
	int* p = null;
	switch
	{
		case p != null: *p = 1;
		default: gx = 1;
	}
}

fn void case_never_matches()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 1: *p = 1;
		default: gx = 1;
	}
}

fn void range_never_matches()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 1..5: *p = 1;
		default: gx = 1;
	}
}

fn void case_always_matches()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 0: gx = 1;
		default: *p = 1;
	}
}

fn void case_always_true()
{
	int* p = null;
	switch
	{
		case true: gx = 1;
		default: *p = 1;
	}
}

fn void case_always_returns()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 0: return;
	}
	*p = 1;
}

fn void case_null()
{
	int* p = null;
	switch (p)
	{
		case null: gx = 1;
		default: need(p);
	}
}

fn void shared_case_not_evaluated(bool b)
{
	int* p = &gx;
	switch
	{
		case b:
		case (p = null) == null: *p = 1;
	}
}

fn void macro_null_case() { store(null, 1); }
fn int macro_matching_case() => pick(0, null);

fn void null_in_early_default(int n)
{
	int* p = null;
	switch (n)
	{
		default: *p = 1; // #error: would dereference a null pointer
		case 1: gx = 1;
	}
}

fn void null_in_matching_early_default()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		default: *p = 1; // #error: would dereference a null pointer
		case 1: gx = 1;
	}
}

fn void null_in_matching_range()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		default: gx = 1;
		case 0..5: *p = 1; // #error: would dereference a null pointer
	}
}

fn void early_default_not_reached()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		default: *p = 1;
		case 0: gx = 1;
	}
}

fn void range_always_matches()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 0..5: gx = 1;
		default: *p = 1;
	}
}

fn void early_default_not_reached_range()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		default: *p = 1;
		case 0..5: gx = 1;
	}
}
