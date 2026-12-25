// #opt: --warn-deadcode=no
// #opt: --warn-bugs=error
// #opt: --warn-builtin=no
// #safe: yes
module test @export;

struct Foo { int x; }
bitstruct Bits : int { int a : 0..3; bool b : 4; }

<* @require n > 0 *>
fn void positive(int n) {}

<* @require n > 0 *>
fn void positive_first(int n, int m) {}

<* @require p != null : "p is 100% needed" *>
fn int need(int* p) { return *p; }

<* @require a > 0 && b > 0 *>
fn void both_positive(int a, int b) {}

<* @require p == null || n > 0 *>
fn void either(int* p, int n) {}

<* @require s.len > 0 *>
fn int first(int[] s) => s[0];

<* @require a.len > 0 *>
fn void first_filled(int[] a, int[] b) {}

<* @require b *>
fn void first_true(bool b, bool c) {}

<* @require n > 0 *>
fn void Foo.with_contract(&self, int n) {}

<* @param [&in] p
 @require p.x > 0 *>
fn void ref_contract(Foo* p) {}

<* @require positive_value(n) *>
fn void nested(int n) {}

<* @pure *>
fn bool positive_value(int n) => n > 0;

fn void contract_zero()
{
	int n = 0;
	positive(n); // #error: @require "n > 0" violated
}

fn void contract_negative(int n)
{
	if (n < 0) positive(n); // #error: @require "n > 0" violated
}

fn void contract_message()
{
	int* p = null;
	need(p); // #error: p is 100% needed
}

fn void contract_second_part(int a)
{
	int b = 0;
	both_positive(a, b); // #error: violated
}

fn void contract_empty_slice()
{
	int[] s;
	first(s); // #error: @require "s.len > 0" violated
}

fn void contract_narrows_null(int* p)
{
	need(p);
	assert(p == null); // #error: always false
}

fn void contract_narrows_sign(int n)
{
	positive(n);
	assert(n <= 0); // #error: always false
}

fn void contract_narrows_with_other_written(int n, int m)
{
	positive_first(n, m = 3);
	assert(n <= 0); // #error: always false
}

fn void contract_continues(int n)
{
	positive(n);
	int* q = null;
	*q = 1; // #error: would dereference a null pointer
}

fn void contract_continues_after_write(int n)
{
	positive_first(n, n = 0);
	int* p = null;
	*p = 1; // #error: would dereference a null pointer
}

fn void contract_method_null()
{
	Foo* p = null;
	p.with_contract(1); // #error: known to be null
}

<* doc *>
fn void contract_method_maybe_null(Foo* p)
{
	p.with_contract(1); // #error: may be called on a null value
}

fn void contract_ref_reported_once()
{
	Foo* p = null;
	ref_contract(p); // #error: This value is null
}

fn void builtin_arg()
{
	int* p = null;
	int x = $$bswap(*p); // #error: would dereference a null pointer
}

fn void builtin_unreachable(int n)
{
	int* p = null;
	if (n > 0) $$unreachable();
	*p = 1; // #error: would dereference a null pointer
}

fn void ternary_then(int n)
{
	int* p = null;
	int x = n > 0 ? *p : 1; // #error: would dereference a null pointer
}

fn void ternary_else(int n)
{
	int* p = null;
	int x = n > 0 ? 1 : *p; // #error: would dereference a null pointer
}

fn void ternary_cond()
{
	int* p = null;
	int x = *p > 0 ? 1 : 2; // #error: would dereference a null pointer
}

fn void ternary_both_null(int n)
{
	int* p = null;
	int* q = n > 0 ? p : null;
	*q = 1; // #error: would dereference a null pointer
}

fn void ternary_known_cond()
{
	int* p = null;
	int* q = p ? &&1 : p;
	*q = 1; // #error: would dereference a null pointer
}

fn void ternary_sign(int n, int[] s)
{
	int i = n > 0 ? -1 : -2;
	s[i] = 1; // #error: always negative
}

fn void bitstruct_assign()
{
	Bits* p = null;
	p.a = 1; // #error: would dereference a null pointer
}

fn void bitstruct_op_assign()
{
	Bits* p = null;
	p.a += 1; // #error: would dereference a null pointer
}

fn void bitstruct_assign_value()
{
	Bits b;
	int* p = null;
	b.a = *p; // #error: would dereference a null pointer
}

fn void swizzle()
{
	int[<4>]* p = null;
	int[<2>] v = (*p).xy; // #error: would dereference a null pointer
}

fn void array_pointer_to_slice()
{
	int[3]* p = null;
	int[] s = p; // #error: would slice a null pointer
}

fn void array_pointer_slice_has_length()
{
	int[3] a;
	int[] s = &a;
	int* p = null;
	if (s.len > 0) *p = 1; // #error: would dereference a null pointer
}

fn void ok_contract(int n)
{
	if (n > 0) positive(n);
	positive(1);
	positive(n);
	nested(n);
}

<* doc *>
fn void ok_contract_checks_param(int* p)
{
	need(p);
	*p = 1;
}

<* doc *>
fn void ok_contract_checks_index(int[] s, int n)
{
	positive(n);
	s[n] = 1;
}

fn void ok_either()
{
	int* p = null;
	either(p, 0);
	either(null, 0);
}

fn void ok_first(int[] s)
{
	if (s.len) first(s);
}

fn void ok_decremented_by_later_argument(int n)
{
	positive_first(n, --n);
	assert(n == 0);
}

fn void ok_bool_written_by_later_argument(bool x, bool y)
{
	first_true(x, x = y);
	assert(!x);
}

fn void ok_slice_written_by_later_argument(int[] s)
{
	first_filled(s, s = {});
	assert(s.len == 0);
}

fn void ok_contract_in_loop(int n)
{
	int x;
	int* p = null;
	for (int i = 0; i < n; i++)
	{
		p = i > 0 ? p : &x;
		positive(i + 1);
		*p = 1;
	}
}

fn void ok_ternary_guard(int* p)
{
	int x = p ? *p : 0;
}

<* doc *>
fn int ok_ternary_param(int* p) => p ? *p : 0;

<* doc *>
fn int ok_ternary_param_negated(int* p) => !p ? 0 : *p;

fn void ok_ternary_mixed(int n, int* a)
{
	int* q = n > 0 ? null : a;
	*q = 1;
}

fn void ok_elvis()
{
	int x;
	int* p = null;
	int* q = p ?: &x;
	*q = 1;
}

fn void ok_trap()
{
	int* p = null;
	if (!p) $$trap();
	*p = 1;
}

fn void ok_unreachable()
{
	int* p = null;
	if (!p) $$unreachable();
	*p = 1;
}

fn void ok_store_through_builtin()
{
	int x;
	int* p = null;
	$$volatile_store(&p, &x);
	*p = 1;
}

fn void ok_bitstruct(Bits b)
{
	b.a = 3;
	b.b |= true;
	b.a += 1;
}

macro bool @forward(#v) => #v;
macro bool is_set(p) => p != null;

<* @require is_set(p) *>
fn int ok_contract_macro_with_param(int* p) => *p;

fn void unlikely_not_null()
{
	int* p = null;
	if (@unlikely(p != null)) return;
	*p = 1; // #error: would dereference a null pointer
}

fn void likely_narrows(int* p)
{
	if (@likely(p != null)) return;
	*p = 1; // #error: would dereference a null pointer
}

fn void unlikely_inner()
{
	int* p = null;
	if (@unlikely(*p > 1)) return; // #error: would dereference a null pointer
}

fn void unlikely_sign(int i, int[] s)
{
	if (@unlikely(i < 0)) s[i] = 1; // #error: always negative
}

fn void expect_second_argument(int n)
{
	int* p = null;
	if ($$expect(n, *p)) return; // #error: would dereference a null pointer
}

<* doc *>
fn int unlikely_unrelated(int* p, int n)
{
	if (@unlikely(n > 1)) n = 1;
	return *p; // #error: may dereference a null pointer
}

fn void ok_unlikely_return()
{
	int* p = null;
	if (@unlikely(!p)) return;
	*p = 1;
}

<* doc *>
fn int ok_unlikely_replaced(int* p)
{
	int x = 3;
	if (@unlikely(!p)) p = &x;
	return *p;
}

<* doc *>
fn int ok_unlikely_probability(int* p)
{
	int x = 3;
	if (@unlikely(!p, 0.9)) p = &x;
	return *p;
}

<* doc *>
fn int ok_unlikely_index(int i, int[] s)
{
	if (@unlikely(i < 0)) i = 0;
	return s[i];
}

<* doc *>
fn int ok_forwarding_macro(int* p)
{
	int x;
	if (@unlikely(@forward(!p))) p = &x;
	return *p;
}

fn void ok_likely_sign()
{
	int i = 0;
	if (@likely(i > 0)) positive(i);
}

<* doc *>
fn int ok_likely_ternary(int* p) => @likely(p != null) ? *p : 0;

<* doc *>
fn void likely_assert_param(int* p)
{
	assert(@likely(p != null)); // #error: may fail
}

fn void ok_expect_second_argument_writes(int* q)
{
	int* p = null;
	if ($$expect(p == null, (p = q) != null)) *p = 1;
}

fn void ok_expect_int_second_argument_writes(int n)
{
	bool b;
	if ($$expect(n, (int)(b = !b)) == 0) assert(b);
}

<*
 doc
 @require @likely(p == q)
*>
fn int ok_likely_contract(int* p, int* q) => *p;

<* doc *>
fn int ok_likely_contract_caller(int* p, int* q)
{
	ok_likely_contract(p, q);
	return *p;
}

<*
 doc
 @require @forward(p == q) && q != null
*>
fn int ok_forwarded_contract(int* p, int* q) => *p;
