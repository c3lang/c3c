// #opt: --use-stdlib=no
// #opt: --no-entry
module test;

struct Foo { int a; }
fn bool Foo.ok(&self) => self.a == 1;
macro @deref(#p) => *#p;

<*
 @require p == null || *p == 1
*>
fn void null_or_one(int* p) {}

<*
 @require !p || *p == 1
*>
fn void not_or_one(int* p) {}

<*
 @require p ? *p == 1 : true
*>
fn void ternary_one(int* p) {}

<*
 @require a == null || a.type == int
*>
fn void null_or_int(any* a) {}

<*
 @require !p || p.ok()
*>
fn void null_or_ok(Foo* p) {}

<*
 @require p == null || (b ? *p == 1 : *p == 2)
*>
fn void null_or_nested(int* p, bool b) {}

<*
 @require p == null || @deref(p) == 1
*>
fn void null_or_macro(int* p) {}

<*
 @require p == null || *p == 1
*>
macro void null_or_one_macro(int* p) {}

fn void main()
{
	null_or_one(null);
	not_or_one(null);
	ternary_one(null);
	null_or_int(null);
	null_or_ok(null);
	null_or_nested(null, true);
	null_or_macro(null);
	null_or_one_macro(null);
}
