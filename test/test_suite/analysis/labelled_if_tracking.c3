// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;

int gx;
int* gp;

fn void both_arms_set(bool b)
{
	int* p = null;
	if FOO: (b)
	{
		p = &gx;
		break FOO;
	}
	else
	{
		p = &gx;
	}
	*p = 1;
}

fn void only_break_continues(bool b)
{
	int* p = null;
	if FOO: (b)
	{
		p = &gx;
		if (gx) break FOO;
		p = null;
		return;
	}
	else
	{
		return;
	}
	*p = 1;
}

fn void break_in_then(bool b)
{
	int* p = &gx;
	if FOO: (b)
	{
		p = null;
		break FOO;
	}
	else
	{
		p = null;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void break_in_else(bool b)
{
	int* p = &gx;
	if FOO: (b)
	{
		p = null;
	}
	else
	{
		p = null;
		break FOO;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void break_is_the_only_way_out()
{
	int* p = &gx;
	if FOO: (true)
	{
		p = null;
		if (gx) break FOO;
		return;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void break_runs_defer(bool b)
{
	int* p = &gx;
	if FOO: (b)
	{
		defer p = null;
		break FOO;
	}
	else
	{
		p = null;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void break_from_loop(bool b)
{
	int* p = &gx;
	if FOO: (b)
	{
		while (gx)
		{
			p = null;
			break FOO;
		}
		p = null;
	}
	else
	{
		p = null;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void break_from_switch(bool b)
{
	int* p = &gx;
	if FOO: (b)
	{
		switch (gx)
		{
			case 2:
				p = null;
				break FOO;
			default:
				p = null;
		}
	}
	else
	{
		p = null;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void break_outer_from_nested(bool b)
{
	int* p = &gx;
	if FOO: (b)
	{
		if BAR: (gx)
		{
			p = null;
			if (gx > 2) break FOO;
			break BAR;
		}
		p = null;
	}
	else
	{
		p = null;
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void break_loop_from_if()
{
	int* p = &gx;
	while LOOP: (gx)
	{
		if FOO: (gx > 1)
		{
			p = null;
			break LOOP;
		}
		*p = 1;
	}
}

macro int pick(int* p, bool $c)
{
	if FOO: ($c)
	{
		if (gx) break FOO;
		return 1;
	}
	return *p; // #error: would dereference a null pointer
}

fn void in_macro()
{
	pick(&gx, false);
	pick(null, true);
}

fn void stored_address(bool b)
{
	int x;
	if FOO: (b)
	{
		gp = &x; // #error: The address of a local variable is stored here
		break FOO;
	}
	else
	{
		return;
	}
}

fn void cleared_address(bool b)
{
	int x;
	if FOO: (b)
	{
		gp = &x;
		if (gx) break FOO;
	}
	gp = null;
}

<* @param [in] p *>
fn int break_is_not_an_exit(int* p, bool b)
{
	if FOO: (b)
	{
		break FOO;
	}
	return *p; // #error: This may dereference a null pointer
}

<* @param [in] p *>
fn int break_or_return_in_if(int* p, bool b)
{
	if FOO: (b)
	{
		if (gx) break FOO;
		return 0;
	}
	return *p;
}

<* @param [in] p *>
fn int break_or_return_in_else(int* p, bool b)
{
	if FOO: (b)
	{
		gx = 1;
	}
	else
	{
		if (gx) break FOO;
		return 0;
	}
	return *p;
}

<* @param [in] p *>
fn int break_or_return_in_loop(int* p, bool b)
{
	while (gx)
	{
		if (b) break;
		return 0;
	}
	return *p;
}

<* @param [in] p *>
fn int break_or_return_in_switch(int* p, int v)
{
	switch (v)
	{
		case 1:
			if (gx) break;
			return 0;
		default:
			break;
	}
	return *p;
}

<* @param [in] p *>
fn int nextcase_or_return(int* p, int v)
{
	switch (v)
	{
		case 1:
			if (gx) nextcase;
			return 0;
		case 2:
			gx = 1;
		default:
			break;
	}
	return *p;
}

<* @param [in] p *>
fn int no_exit_in_switch(int* p, int v)
{
	switch (v)
	{
		case 1: break;
		default: gx = 1;
	}
	return *p; // #error: This may dereference a null pointer
}

extern fn int? fails();
extern fn void stop() @noreturn;

macro int all_cases_return(int v)
{
	switch (v)
	{
		case 1: return 10;
		case 2: return 20;
		default: return 30;
	}
}

macro int constant_case_returns()
{
	switch (1)
	{
		case 1: return 10;
		default: return 30;
	}
}

<* @param [in] p *>
fn int after_all_cases_return(int* p)
{
	int x = all_cases_return(gx);
	return *p; // #error: This may dereference a null pointer
}

<* @param [in] p *>
fn int after_constant_case_returns(int* p)
{
	int x = constant_case_returns();
	return *p; // #error: This may dereference a null pointer
}

<* @param [in] p *>
fn int? defer_try_does_not_run_on_failure(int* p)
{
	defer try
	{
		if (gx) stop();
	}
	defer catch gx = *p; // #error: This may dereference a null pointer
	return fails();
}

<* @param [in] p *>
fn int? exit_before_failure(int* p)
{
	if (gx) return 1;
	defer catch gx = *p;
	return fails();
}
