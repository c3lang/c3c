// Names that differ only in where a `.` or `_` is, which the C backend has to keep apart.
module similar_names::sub;

fn int call() @noinline => 1;
fn int exported() @noinline => 2;
int value = 3;

module similar_names;
import similar_names::sub;

fn int sub__call() @noinline => 11;
fn int sub__exported() @export @noinline => 12;
int sub__value = 13;

fn int target() @noinline => 4;
fn int renamed() @cname("similar_names__target") @noinline => 14;

struct Foo { int a; }
struct Foo__bar { long a; }
fn int Foo.bar__baz(&self) @noinline => 5;
fn int Foo__bar.baz(&self) @noinline => 15;

struct Tail { int a; }
struct Tail_ { int a; }
fn int Tail._get(&self) @noinline => 6;
fn int Tail_.get(&self) @noinline => 16;

struct Foop { int[4] a; }
fn int last(Foop[] list) @noinline => list[1].a[3];
fn int last_pointer(Foo*[] list) @noinline => list[1].a;

bitstruct Bits : int { int a : 0..3; }
struct Bits_set_a { int a; }

enum Kind : (int v)
{
	FIRST { 7 },
	SECOND { 8 },
}
fn int Kind.assoc_v(self) @noinline => 17;
fn int kind_value(Kind kind) @noinline => kind.v;

fn void functions() @test
{
	assert(sub::call() == 1 && sub__call() == 11);
	assert(sub::exported() == 2 && sub__exported() == 12);
	assert(target() == 4 && renamed() == 14);
}

fn void globals() @test
{
	sub::value++;
	sub__value++;
	assert(sub::value == 4 && sub__value == 14);
}

fn void methods() @test
{
	Foo foo;
	Foo__bar foo_bar;
	Tail tail;
	Tail_ other_tail;
	assert(foo.bar__baz() == 5 && foo_bar.baz() == 15);
	assert(tail._get() == 6 && other_tail.get() == 16);
}

fn void types() @test
{
	Foo foo = { 9 };
	Foo*[2] pointers = { &foo, &foo };
	Foop[2] values;
	values[1].a[3] = 7;
	assert(last(&values) == 7 && last_pointer(&pointers) == 9);

	Bits bits;
	bits.a = 3;
	Bits_set_a other = { 4 };
	assert(bits.a == 3 && other.a == 4);

	assert(kind_value(SECOND) == 8 && Kind.SECOND.assoc_v() == 17);
}
