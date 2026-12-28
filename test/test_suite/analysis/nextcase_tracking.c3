// #opt: --use-stdlib=no
// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;

int gx;
int*? gop;

macro int pick(int n, int* p)
{
	switch (n)
	{
		case 0: nextcase;
		case 1: return p ? *p : 0;
		default: return *p;
	}
}

fn void null_in_next_case(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: nextcase;
		case 2: *p = 1; // #error: would dereference a null pointer
		default: gx = 1;
	}
}

fn void null_set_before_nextcase()
{
	int n = 0;
	int* p = &gx;
	switch (n)
	{
		case 0: p = null; nextcase;
		case 1: *p = 1; // #error: would dereference a null pointer
		default: gx = 1;
	}
}

fn void null_through_two_cases()
{
	int n = 0;
	int* p = &gx;
	switch (n)
	{
		case 0: p = null; nextcase;
		case 1: gx = 1; nextcase;
		case 2: *p = 1; // #error: would dereference a null pointer
		default: gx = 1;
	}
}

fn void null_after_switch(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: gx = 1; nextcase;
		default: gx = 1;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void null_in_default(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: nextcase default;
		default: *p = 1; // #error: would dereference a null pointer
	}
}

fn void null_in_shared_case(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: nextcase 2;
		case 3:
		case 2: *p = 1; // #error: would dereference a null pointer
		default: gx = 1;
	}
}

fn void null_after_early_default(int n)
{
	int* p = null;
	switch (n)
	{
		default: nextcase;
		case 1: *p = 1; // #error: would dereference a null pointer
		case 2: gx = 1;
	}
}

fn void null_set_by_defer()
{
	int n = 0;
	int* p = &gx;
	switch (n)
	{
		case 0:
			defer p = null;
			nextcase;
		case 1: *p = 1; // #error: would dereference a null pointer
		default: gx = 1;
	}
}

fn void null_after_nested_switch(int n)
{
	int* p = null;
	switch (n)
	{
		case 1:
			switch (gx)
			{
				case 1: gx = 2; nextcase;
				default: gx = 1;
			}
		default: gx = 2;
	}
	*p = 1; // #error: would dereference a null pointer
}

<* doc *>
fn void param_after_nextcase(int* p, int n)
{
	switch (n)
	{
		case 1: gx = 1; nextcase;
		case 2: gx = 2;
		default: gx = 3;
	}
	*p = 1; // #error: may dereference a null pointer
}

fn void set_before_nextcase()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 0: p = &gx; nextcase;
		case 1: *p = 1;
		default: gx = 1;
	}
}

fn void set_or_null_in_next_case(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: p = &gx; nextcase;
		case 2: if (p) *p = 1;
		default: gx = 1;
	}
}

fn void set_again_in_next_case(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: nextcase;
		case 2: p = &gx;
		default: return;
	}
	*p = 1;
}

fn void set_by_defer()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		case 0:
			defer p = &gx;
			nextcase;
		case 1: *p = 1;
		default: gx = 1;
	}
}

fn void sometimes_nextcase(int n, bool b)
{
	int* p = null;
	switch (n)
	{
		case 1:
			p = &gx;
			if (b) nextcase;
		case 2: p = &gx;
		default: return;
	}
	*p = 1;
}

fn void nextcase_in_loop(int n)
{
	int* p = null;
	switch (n)
	{
		case 1:
			while (gx < 3)
			{
				gx++;
				p = &gx;
				nextcase;
			}
			p = &gx;
		default: p = &gx;
	}
	*p = 1;
}

fn void nextcase_to_outer()
{
	int n = 0;
	int* p = null;
	switch FOO: (n)
	{
		case 0:
			p = &gx;
			switch (gx)
			{
				case 1: nextcase FOO: 1;
				default: return;
			}
		case 1: *p = 1;
		default: gx = 1;
	}
}

fn void early_default_not_reached()
{
	int n = 0;
	int* p = null;
	switch (n)
	{
		default: nextcase;
		case 1: *p = 1;
		case 0: gx = 1;
	}
}

fn void escape_cleared_in_next_case(int n)
{
	int x;
	gop = &x;
	switch (n)
	{
		case 1: gx = 1; nextcase;
		default: gop = null;
	}
}

<* doc *>
fn void param_checked_before_nextcase(int* p)
{
	switch (gx)
	{
		case 1:
			if (!p) return;
			nextcase;
		default: gx = 1;
	}
	*p = 1;
}

fn void backward_jump(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: if (p) *p = 1;
		case 2: p = &gx; nextcase 1;
		default: gx = 1;
	}
}

fn void jump_past_a_case(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: p = &gx; nextcase 3;
		case 2: gx = 1;
		case 3: if (p) *p = 1;
		default: gx = 1;
	}
}

fn void jump_to_value(int n)
{
	int* p = null;
	switch (n)
	{
		case 1: p = &gx; nextcase gx;
		case 2: if (p) *p = 1;
		default: gx = 1;
	}
}

fn int macro_nextcase() => pick(0, null);
