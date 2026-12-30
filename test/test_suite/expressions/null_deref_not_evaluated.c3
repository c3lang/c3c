// #opt: --use-stdlib=no
module test;

struct Foo { int a; }
fn bool Foo.ok(&self) => self.a == 1;
macro @deref(#p) => *#p;
macro @deref_nested(#p, bool b) => b ? @deref(#p) : 1;
macro @either(#a, #b) => #a || #b;
macro @both(#a, #b) => #a && #b;
<* @require p != null *>
fn bool is_one(int* p) => *p == 1;
macro @safe_is_one(#p) => #p != null && is_one(#p);

fn void not_evaluated(bool b)
{
	bool x = true || *(int*)null == 1;
	x = false && *(int*)null == 1;
	x = true || ((Foo*)null).ok();
	x = true || ((Foo*)null).a == 1;
	x = true || (b && *(int*)null == 1);
	x = true || (b ? *(int*)null == 1 : false);
	int y = true ? 1 : *(int*)null;
	y = false ? *(int*)null : 1;
}

fn void not_evaluated_in_macro(bool b)
{
	bool x = true || @deref((int*)null) == 1;
	x = false && @deref_nested((int*)null, b) == 1;
	x = @either(true, *(int*)null == 1);
	x = @both(false, *(int*)null == 1);
	int y = true ? 1 : @deref((int*)null);
}

fn void contract_not_evaluated()
{
	bool x = true || is_one(null);
	x = false && is_one(null);
	x = true ? false : is_one(null);
	x = @safe_is_one((int*)null);
}

fn void evaluated_or()
{
	bool x = false || *(int*)null == 1; // #error: Dereferencing null is not allowed
}

fn void evaluated_and()
{
	bool x = true && *(int*)null == 1; // #error: Dereferencing null is not allowed
}

fn void evaluated_ternary()
{
	int x = true ? *(int*)null : 1; // #error: Dereferencing null is not allowed
}

fn void evaluated_method()
{
	bool x = false || ((Foo*)null).ok(); // #error: known to be null
}

fn void evaluated_macro_argument()
{
	bool x = @both(true, *(int*)null == 1); // #error: Dereferencing null is not allowed
}

fn void evaluated_contract()
{
	bool x = true && is_one(null); // #error: @require "p != null" violated
}

fn void contract_after_or()
{
	bool x = true || is_one(null);
	x = is_one(null); // #error: @require "p != null" violated
}

fn void after_or()
{
	bool x = true || *(int*)null == 1;
	int y = *(int*)null; // #error: Dereferencing null is not allowed
}

fn void after_ternary()
{
	int x = true ? 1 : *(int*)null;
	int y = *(int*)null; // #error: Dereferencing null is not allowed
}

fn void after_defined()
{
	$if $defined(true || (Foo){}): $endif
	int y = *(int*)null; // #error: Dereferencing null is not allowed
}
