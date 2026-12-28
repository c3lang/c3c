// #opt: --use-stdlib=no
// #opt: --warn-deadcode=no
// #opt: --warn-bugs=error
module test @export;
extern fn int ext();
int g;
typedef MyInt = int;
bitstruct Bits : uint { bool a : 0; }
bitstruct IBits : int { bool a : 0; }

// Documented parameters

<* @param val *>
fn void bad_basic(int val)
{
	assert(val > 0); // #error: may fail
}

<*
 @param val
 @require val > 0
*>
fn void ok_require(int val)
{
	assert(val > 0);
}

fn void ok_undocumented(int val)
{
	assert(val > 0);
}

<* @param val *>
fn void ok_checked(int val)
{
	if (val <= 0) return;
	assert(val > 0);
}

<* @param val *>
fn void bad_copy(int val)
{
	int y = val;
	assert(y != 0); // #error: may fail
}

<* @param val *>
fn void bad_reported_once(int val)
{
	assert(val >= 0); // #error: may fail
	assert(val >= 0);
}

<* @param val *>
fn void ok_compared_to_global(int val)
{
	assert(val > g);
}

<* @param val *>
fn void ok_compared_to_call(int val)
{
	assert(val > ext());
}

<* @require val >= 0 *>
fn void ok_require_counts_as_check(int val)
{
	assert(val > 0);
}

<* @require val >= 0 *>
fn void ok_require_ge(int val)
{
	assert(val > -1);
	assert(val != -5);
}

<* @param u *>
fn void ok_unsigned(uint u)
{
	if (u == 0) return;
	assert(u > 0);
}

<* @param u *>
fn void bad_unsigned(uint u)
{
	assert(u > 0); // #error: may fail
}

<*
 @param a
 @param b
*>
fn void bad_two_params(int a, int b)
{
	assert(a < b); // #error: may fail
}

<* @param val *>
fn void ok_guarded(int val)
{
	if (ext()) assert(val > 0);
}

<* @param x *>
fn void ok_clamped(int x)
{
	if (x > 10) x = 10;
	assert(x <= 10);
}

<* @param x *>
fn void ok_clamped_in_loop(int x)
{
	while (x > 100) x -= 100;
	assert(x <= 100);
}

<* @param val *>
fn void ok_int_bool(int val)
{
	if (!val) return;
	assert(val != 0);
}

<* @param val *>
fn void bad_typedef(MyInt val)
{
	assert(val > (MyInt)0); // #error: may fail
}

<* @param flag *>
fn void bad_bool_param(bool flag)
{
	assert(flag); // #error: may fail
}

// Known values

fn void bad_always_false()
{
	int x = -3;
	assert(x > 0); // #error: always false
}

fn void ok_after_assign()
{
	int x = 5;
	if (ext()) x = 7;
	assert(x > 0);
	assert(x != 0);
}

fn void bad_after_join()
{
	int x = 5;
	if (ext()) x = 0;
	if (x) return;
	assert(x != 0); // #error: always false
}

fn void bad_narrowed_compare()
{
	int x = ext();
	if (x > 0)
	{
		assert(x <= 0); // #error: always false
	}
}

fn void bad_narrowed_not()
{
	int x = ext();
	if (!x)
	{
		assert(x != 0); // #error: always false
	}
}

fn void bad_constant_left()
{
	int x = ext();
	if (0 < x)
	{
		assert(x < 0); // #error: always false
	}
}

fn void bad_unsigned_zero()
{
	uint u;
	assert(u > 0); // #error: always false
}

fn void bad_typedef_known()
{
	MyInt x = (MyInt)-1;
	assert(x >= (MyInt)0); // #error: always false
}

// Loops

fn void ok_loop()
{
	for (int i = 0; i < 10; i++)
	{
		assert(i >= 0);
	}
}

fn void ok_loop_down()
{
	int i = 10;
	while (i > 0) i--;
	assert(i <= 0);
}

fn void bad_loop_exit()
{
	int i = 10;
	while (i > 0) i--;
	assert(i > 0); // #error: always false
}

// Arithmetic

fn void bad_mult_zero()
{
	int x = ext();
	int y = x * 0;
	assert(y != 0); // #error: always false
}

fn void bad_add_assign_zero()
{
	int x = ext();
	if (x <= 0) return;
	int t = 0;
	t += x;
	assert(t <= 0); // #error: always false
}

fn void bad_sub_zero()
{
	int x = ext();
	if (x >= 0) return;
	int y = x - 0;
	assert(y >= 0); // #error: always false
}

fn void bad_div_zero_left()
{
	int x = ext();
	int y = 0 / x;
	assert(y != 0); // #error: always false
}

fn void bad_and_negative()
{
	int a = ext();
	int b = ext();
	if (a >= 0 || b >= 0) return;
	assert((a & b) >= 0); // #error: always false
}

fn void bad_or_negative()
{
	int a = ext();
	int b = ext();
	if (a >= 0) return;
	assert((a | b) >= 0); // #error: always false
}

fn void bad_and_not_negative()
{
	int a = ext();
	int b = ext();
	if (a < 0) return;
	assert((a & b) < 0); // #error: always false
}

fn void bad_shift_zero()
{
	int x = ext();
	if (x <= 0) return;
	int y = x << 0;
	assert(y <= 0); // #error: always false
}

fn void ok_add_may_wrap()
{
	int x = ext();
	if (x <= 0) return;
	int y = x + x;
	assert(y > 0);
}

fn void ok_mult_may_wrap()
{
	int x = ext();
	if (x <= 0) return;
	int y = x * 2;
	assert(y > 0);
}

fn void ok_negate_unknown()
{
	int x = ext();
	if (x <= 0) return;
	int y = 0 - x;
	assert(y < 0);
}

fn void ok_xor_self()
{
	int x = ext();
	int y = x ^ x;
	assert(y == 0);
}

// Recasts that change the type kind don't keep the sign

fn void ok_bitstruct_to_unsigned()
{
	int i = -1;
	uint u = (uint)(Bits)i;
	assert(u > 0);
}

fn void ok_bitstruct_to_signed()
{
	uint u = uint::max;
	int i = (int)(IBits)u;
	assert(i < 0);
}

fn void ok_bitstruct_no_narrowing()
{
	int i = ext();
	if ((uint)(Bits)i > 0)
	{
		assert(i < 0);
	}
}

fn void ok_bitstruct_compare(uint u)
{
	assert((Bits)u == (Bits)0);
}

fn void bad_plus_keeps_sign()
{
	int x = -3;
	assert(+x > 0); // #error: always false
}

<*
 @param val
 @param n
 @require n > 0
*>
fn void bad_unrelated_require(int val, int n)
{
	assert(val > 0); // #error: may fail
}

<*
 @param val
 @param y
*>
fn void ok_while_return_excuses(int val, int y)
{
	while (y > 5) return;
	assert(val > 0);
}

<*
 @param val
 @param n
*>
fn void ok_for_return_excuses(int val, int n)
{
	for (int i = 0; i < n; i++) return;
	assert(val > 0);
}

<*
 @param val
 @param y
*>
fn void bad_while_body_continues(int val, int y)
{
	while (y > 5) y--;
	assert(val > 0); // #error: may fail
}

<*
 @param val
*>
fn void bad_do_while_false_no_excuse(int val)
{
	do { ext(); } while (false);
	assert(val > 0); // #error: may fail
}

<*
 @param val
*>
fn void bad_known_false_loop_no_excuse(int val)
{
	int x = 0;
	while (x > 5) x++;
	assert(val > 0); // #error: may fail
}

<*
 @param val
*>
fn void bad_empty_for_no_excuse(int val)
{
	for (int i = 0; i < 0; i++) ext();
	assert(val > 0); // #error: may fail
}

fn bool valid(int v) => v > 3;

<*
 @param val
 @require valid(val)
*>
fn void ok_require_call_excuses(int val)
{
	assert(val > 0);
}

<*
 @param val
 @param n
 @require valid(n) && n > 0
*>
fn void ok_require_partly_call_excuses(int val, int n)
{
	assert(val > 0);
}

<*
 @param a
 @param b
 @require (a > 0) == (b > 0)
*>
fn void ok_require_relating_params(int a, int b)
{
	assert((a > 0) == (b > 0));
}

<*
 @param a
 @param b
 @require a == b
*>
fn void ok_require_equal_bools(bool a, bool b)
{
	assert(a == b);
}

const bool FEAT_OFF = false;

<*
 @param a
 @param b
 @param n
 @require a == b && n > 0
*>
fn void ok_require_split_mixed(bool a, bool b, int n)
{
	assert(a == b);
}

<*
 @param a
 @param b
 @require a == b && a
*>
fn void ok_require_split_order(bool a, bool b)
{
	assert(b);
}

<*
 @param val
 @param n
 @require n > 0 && n < 10
*>
fn void bad_require_split_unrelated(int val, int n)
{
	assert(val > 0); // #error: may fail
}

<* @require n > 0 && FEAT_OFF *> // #error: violated
fn void bad_require_split_const(int n)
{
}

<* @require n > 0 && n < 0 *> // #error: violated
fn void bad_require_split_contradiction(int n)
{
}

<*
 @param n
 @ensure n > 0 && return > 0
*>
fn int bad_ensure_split_location(int n)
{
	if (n > 5) return 1;
	return 0; // #error: violated
}
