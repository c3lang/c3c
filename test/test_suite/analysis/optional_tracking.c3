// #safe: yes
// #opt: --warn-deadcode=no
// #opt: --warn-bugs=error
module test @export;

faultdef FOO;
int* g;
fn int? get() => 1;
fn int*? getp() => null;

fn void? act()
{
}

fn void? check(int* p)
{
	if (!p) return FOO~;
}

macro int? @mac(#x)
{
	if (#x) return FOO~;
	return 2;
}

macro int? mreth(x)
{
	int y = get()!;
	return y + x;
}

fn int? e_ret()
{
	int* p = null;
	return *p; // #error: would dereference a null pointer
}

fn int? e_ret_after()
{
	int* p = null;
	act()!;
	return *p; // #error: would dereference a null pointer
}

fn int? e_ret_defer()
{
	int* p = null;
	defer catch
	{
		*p = 1; // #error: would dereference a null pointer
	}
	return FOO~;
}

fn int? e_reth_defer()
{
	int* p = null;
	defer catch
	{
		*p = 1; // #error: would dereference a null pointer
	}
	int x = get()!;
	p = &&1;
	return x;
}

fn int*? e_ret_local()
{
	int x;
	int* y = &x;
	return y; // #error: pointer to a local variable will be invalid
}

fn int? ok_escape_only_on_failure()
{
	int x;
	g = &x;
	get()!;
	g = null;
	return 1;
}

fn void e_unwrap()
{
	int* p = null;
	int x = get()!!;
	*p = x; // #error: would dereference a null pointer
}

fn void e_unwrap_in()
{
	int* p = null;
	int x = @mac(*p > 0)!!; // #error: would dereference a null pointer
}

fn void e_else()
{
	int* p = null;
	int x = get() ?? *p; // #error: would dereference a null pointer
}

fn void e_else_after()
{
	int* p = null;
	int x = get() ?? 1;
	*p = x; // #error: would dereference a null pointer
}

fn void e_else_null()
{
	int* p = getp() ?? null;
	int* q = null;
	*q = 1; // #error: would dereference a null pointer
}

fn void e_catch_body()
{
	int* p = null;
	if (catch get())
	{
		*p = 1; // #error: would dereference a null pointer
	}
}

fn void e_catch_after()
{
	int* p = null;
	if (catch err = get()) return;
	*p = 1; // #error: would dereference a null pointer
}

fn void e_catch_else()
{
	int* p = null;
	if (catch get())
	{
	}
	else
	{
		*p = 1; // #error: would dereference a null pointer
	}
}

fn void e_try_body()
{
	int* p = null;
	if (try x = get())
	{
		*p = x; // #error: would dereference a null pointer
	}
}

fn void e_try_after()
{
	int* p = null;
	if (try x = get())
	{
	}
	*p = 1; // #error: would dereference a null pointer
}

fn void e_try_chain()
{
	int* p = null;
	if (try x = get() && try y = get())
	{
		*p = x; // #error: would dereference a null pointer
	}
}

fn void e_try_loop()
{
	int* p = null;
	while (try x = get())
	{
		*p = x; // #error: would dereference a null pointer
	}
}

fn void e_ignored()
{
	int* p = null;
	(void)get();
	*p = 1; // #error: would dereference a null pointer
}

fn void e_stmt_void()
{
	int* p = null;
	(void)act();
	*p = 1; // #error: would dereference a null pointer
}

fn void e_optvar()
{
	int* p = null;
	int? x = get();
	*p = 1; // #error: would dereference a null pointer
}

fn void e_optvar_fault()
{
	int* p = null;
	int? x = FOO~;
	*p = 1; // #error: would dereference a null pointer
}

fn void e_optvar_catch()
{
	int* p = null;
	int? x = get();
	if (catch x) return;
	*p = x; // #error: would dereference a null pointer
}

fn void e_optassign()
{
	int* p = null;
	int? x;
	x = get();
	*p = 1; // #error: would dereference a null pointer
}

fn void? e_mac_reth()
{
	int* p = null;
	mreth(1)!;
	*p = 1; // #error: would dereference a null pointer
}

fn void? only_fail()
{
	return FOO~;
}

fn void e_arg()
{
	int* p = null;
	if (catch check(p)) *p = 1; // #error: would dereference a null pointer
}

fn void e_opt_arg(int* p)
{
	int? x = get();
	if (catch y = x + *p)
	{
		p = null;
		*p = 1; // #error: would dereference a null pointer
	}
}

<* @require n > 0 *>
fn int? req(int n) => n;

fn void e_req()
{
	int n = 0;
	if (catch req(n)) return; // #error: violated
}

fn void e_req_opt()
{
	int n = -1;
	int x = req(n) ?? 1; // #error: violated
}

<* @ensure return > 0 *>
fn int? ens()
{
	int* p = null;
	return *p; // #error: would dereference a null pointer
}

<* doc *>
fn int? e_doc(int* p)
{
	return *p; // #error: may dereference a null pointer
}

<* doc *>
fn int? e_doc_else(int* p, int n)
{
	int x = get() ?? 2;
	return *p; // #error: may dereference a null pointer
}

fn void ok_else_set()
{
	int x;
	int* p = null;
	p = getp() ?? &x;
	*p = 1;
}

fn int? ok_reth_order()
{
	int* p = null;
	int x = get()!;
	p = &x;
	return *p;
}

fn void ok_fail_assign()
{
	int x;
	int* p = null;
	if (catch err = get())
	{
		p = &x;
	}
	else
	{
		p = &x;
	}
	*p = 1;
}

fn void ok_always_ret()
{
	int* p = null;
	if (catch only_fail()) return;
}

fn void ok_mac_dead()
{
	int* p = null;
	@mac(false)!!;
	int x;
	p = &x;
	*p = 1;
}

<* doc *>
fn void ok_checked(int* p)
{
	if (catch check(p)) return;
	*p = 1;
}

<* doc *>
fn void? ok_checked2(int* p)
{
	check(p)!;
	*p = 1;
}

<* doc *>
fn void ok_checked3(int* p)
{
	check(p)!!;
	*p = 1;
}

<* doc *>
fn int ok_checked4(int* p)
{
	if (try check(p)) return *p;
	return 0;
}

<* doc *>
fn void ok_param_try(int* p)
{
	if (try x = get() && p != null)
	{
		*p = x;
	}
}

fn void ok_null_chain()
{
	int* p = null;
	if (try x = get() && p != null)
	{
		*p = x;
	}
}

fn void ok_try_ptr()
{
	if (try p = getp())
	{
		*p = 1;
	}
	int* q = getp() ?? null;
	*q = 1;
}

fn int? ok_try_loop()
{
	int* p = null;
	int x;
	while (try y = get())
	{
		if (y > 2) *p = 1;
		p = &x;
	}
	return x;
}

fn void ok_else_loop(int n)
{
	int* p = null;
	int x;
	for (int i = 0; i < n; i++)
	{
		if (i > 0) *p = 1;
		p = getp() ?? &x;
	}
}

fn int? ok_defer()
{
	int* p = null;
	int x;
	defer catch
	{
		if (p) *p = 1;
	}
	defer try
	{
		*p = 1;
	}
	get()!;
	p = &x;
	return 1;
}

fn int? ok_escape()
{
	int x;
	g = &x;
	defer g = null;
	get()!;
	return 1;
}

fn void ok_first()
{
	int? x = get();
	int* p;
	if (try x)
	{
		p = &x;
		*p = 1;
	}
}

<* doc *>
fn void e_ignored_check(int* p)
{
	(void)check(p);
	*p = 1; // #error: may dereference a null pointer
}

<* doc *>
fn void e_catch_logged(int* p)
{
	if (catch check(p))
	{
		g = null;
	}
	*p = 1; // #error: may dereference a null pointer
}

<* doc *>
fn int? e_defer_once(int n)
{
	int* p = null;
	defer *p = 1; // #error: would dereference a null pointer
	if (n == 1) return 1;
	get()!;
	return get();
}

macro int @first(p)
{
	return *p; // #error: would dereference a null pointer
}

fn void e_twice()
{
	int* p = null;
	@first(p);
	@first(p);
}

fn int add(int a, int b) => a + b;

<* doc *>
fn void e_two_raises(int* p)
{
	int x = (get() + get()) ?? 1;
	*p = x; // #error: may dereference a null pointer
}

<* doc *>
fn void e_nested_raise(int* p)
{
	(void)add(get(), get() ?? 2);
	*p = 1; // #error: may dereference a null pointer
}

<* doc *>
fn void e_catch_two(int* p)
{
	if (catch get(), get())
	{
		g = null;
	}
	*p = 1; // #error: may dereference a null pointer
}

<* doc *>
fn void ok_outer_raise(int* p)
{
	(void)add(check3(p), get() ?? *p);
}

<* doc *>
fn void ok_outer_raise2(int* p)
{
	(void)add(check3(p), (get() ?? 1) + *p);
}

<* doc *>
fn void ok_else_exit(int* p)
{
	if (catch check3(p)) unreachable("x");
	*p = 1;
}

<* doc *>
fn void ok_inner_exit(int* p)
{
	(void)add(get(), check3(p)!!);
	*p = 1;
}

<* doc *>
fn void ok_late_check(int* p)
{
	nn(p, check3(p)!!);
}

<* doc *>
fn int? ok_else_reth(int* p)
{
	int x = check3(p) ?? FOO~!;
	*p = x;
	return 1;
}

fn int? check3(int* p)
{
	if (!p) return FOO~;
	return 1;
}

<* @param [&in] p *>
fn void nn(int* p, int x)
{
}
