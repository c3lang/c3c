// #safe: yes
// #opt: --warn-bugs=error
// #opt: --warn-deadcode=no
module test @export;

faultdef MISSING;
enum Kind { AA, BB }
struct Foo { int x; int[4] arr; }
int glob = 1;
Foo gfoo = { .x = 1 };
fn bool valid(Foo* f) @noinline => f && f.x;
fn void? check(void* p) @noinline { if (!p) return MISSING~; }

<* @param f : "optional" *>
fn int cond_first(Foo* f)
{
	if (gfoo.x == 7 || !f) f = &gfoo;
	return f.x;
}

<* @param f : "optional" *>
fn int via_call(Foo* f)
{
	if (!valid(f)) f = &gfoo;
	return f.x;
}

<* @param p : "optional" *>
fn int via_assign(int* p)
{
	int* q;
	if (!(q = p)) { q = &glob; }
	return *q;
}

<* @param p : "optional" *>
fn int via_switch(int* p)
{
	switch { case !p: p = &glob; }
	return *p;
}

<* @param p : "optional" *>
fn int via_switch_null(int* p)
{
	switch (p) { case null: p = &glob; }
	return *p;
}

<* @param p : "optional" *>
fn int via_bool(int* p)
{
	bool missing = !p;
	if (missing) p = &glob;
	return *p;
}

<* @param f : "optional" *>
fn int guarded_copy(Foo* f)
{
	Foo* g = &gfoo;
	if (valid(f)) g = f;
	return g.x;
}

<* @param p : "optional" *>
fn int via_enum(int* p, Kind k)
{
	switch (k) { case AA: if (!p) p = &glob; case BB: p = &glob; }
	return *p;
}

<* @param [&in] f
   @param i : "index" *>
fn int index_order(Foo* f, int i)
{
	if (i >= f.x || i < 0) i = 0;
	return f.arr[i];
}

<* @param i : "index" *>
fn int index_cast(int[] a, int i)
{
	if ((uint)i >= (uint)a.len) i = 0;
	return a[i];
}

<* @param i : "index" *>
fn int index_switch(int[] a, int i)
{
	switch { case i < 0: i = 0; }
	return a[i];
}

<* @param i : "index" *>
fn int index_guard(int[] a, int i)
{
	int j = 0;
	if (gfoo.x > i && i > 0) j = i;
	return a[j];
}

macro bool misnull(p) => p == null;
fn void use(int* p) {}

<* doc *>
fn int ok_misnull(int* p)
{
	if (misnull(p)) p = &glob;
	return *p;
}

<* doc *>
fn void ok_flag(bool flag)
{
	if (gfoo.x == 7 || !flag) flag = true;
	assert(flag);
}

<* doc *>
fn int ok_range(int n, int[] a)
{
	switch (n) { case int::min..-1: n = 0; }
	return a[n];
}

<* doc *>
fn int ok_ternary(int* p)
{
	int* q = gfoo.x > 1 && p ? p : &glob;
	return *q;
}

<* doc *>
fn int ok_min(int i, int[] a)
{
	while (gfoo.x < 0 && i < 0) i++;
	return a[i];
}

<* doc *>
fn int e_plain(int* p)
{
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_void_call(int* p)
{
	use(p);
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_ignored(int* p)
{
	(void)check(p);
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_catch(int* p)
{
	if (catch check(p)) gfoo.x = 1;
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_deref_in_cond(int* p)
{
	if (*p == 1) return 1; // #error: This may dereference a null pointer
	return 2;
}

<* doc *>
fn int e_field_in_cond(Foo* p)
{
	if (gfoo.x == 3 && p.x == 1) { gfoo.x = 0; }
	return p.x; // #error: This access may dereference a null pointer
}

<* doc *>
fn int e_other(int* p, int* q)
{
	if (!q) q = &glob;
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn int e_one_path(int* p)
{
	if (gfoo.x == 1) { if (!p) p = &glob; }
	return *p; // #error: This may dereference a null pointer
}

<* doc *>
fn void e_assert(int* p)
{
	assert(p != null); // #error: This assertion may fail
}

<* doc *>
fn void ok_assert_with_and(int* p, int* q)
{
	assert(p != null && q != null);
}

<* doc *>
fn void e_assert3(int n)
{
	assert(n > 0); // #error: This assertion may fail
}

<* doc *>
fn int e_index(int i, int[] a)
{
	return a[i]; // #error: This index may be negative
}

<* doc *>
fn int e_macro_arg(int* p)
{
	return misuse(p);
}

macro int misuse(int* p) => *p; // #error: This may dereference a null pointer

fn int certain_after_enum(Kind k)
{
	int* p = &glob;
	switch (k) { case AA: p = null; case BB: p = null; }
	return *p; // #error: This would dereference a null pointer
}

macro @identity(#x) => #x;

<* doc *>
fn int e_index_through_macro(int i, int[] a)
{
	return a[@identity(i)]; // #error: This index may be negative
}

<* @require q != null *>
fn void contract_on_other_param(char c, int* q)
{
}

<* doc *>
fn int e_cast_to_function_with_contract(int[] a, int n)
{
	contract_on_other_param((char)n, &glob);
	return a[n]; // #error: This index may be negative
}

<* @require p == q *>
fn void contract_tests_param(int* p, int* q)
{
}

<* doc *>
fn int ok_tested_by_contract(int* p)
{
	contract_tests_param(p, &glob);
	return *p;
}

const bool TRACE = false;

<* doc *>
fn int e_right_side_never_runs(int* p)
{
	if (TRACE && valid_int(p)) glob = 2;
	return *p; // #error: This may dereference a null pointer
}

fn bool valid_int(int* p) => p != null;

<* doc *>
fn void ok_assert_implication(int* p, int i)
{
	assert(!p || i > 0);
}

<* doc *>
fn void ok_assert_always_true(int a, int b)
{
	assert(a <= b || a > b);
}

<* doc *>
fn void ok_bool_case(bool flag)
{
	switch
	{
		case !flag: flag = true;
	}
	assert(flag);
}

<* doc *>
fn void e_unsigned_to_function_with_contract(uint n)
{
	contract_on_other_param('a', &glob);
	contract_on_other_uint(n, &glob);
	assert(n > 0); // #error: This assertion may fail
}

<* @require q != null *>
fn void contract_on_other_uint(uint n, int* q)
{
}

<* doc *>
fn void ok_slice_len(int[] s, int[] t)
{
	if (gfoo.x == 7 || s.len == 0) s = t[:1];
	assert(s.len > 0);
}

<* doc *>
fn int ok_nested_condition(int* p)
{
	if (gfoo.x == 7 || (!(void*)p || gfoo.x == 9)) p = &glob;
	return *p;
}

<* doc *>
fn int ok_unlikely(int* p)
{
	if (gfoo.x == 7 || @unlikely(!p)) p = &glob;
	return *p;
}

<* doc *>
fn int ok_switch_declaration(int* p)
{
	switch (int* q = p) { case null: p = &glob; }
	return *p;
}

<* doc *>
fn int e_switch_with_runtime_case(int* p, Kind k, Kind other)
{
	switch (k) { case other: p = &glob; case AA: p = &glob; }
	return *p; // #error: This may dereference a null pointer
}

fn int? maybe() => glob ? 1 : MISSING~;

<* doc *>
fn int ok_try_chain(int* p)
{
	if (try y = maybe() && !p) p = &glob;
	return *p;
}
