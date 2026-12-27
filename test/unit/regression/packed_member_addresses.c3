module packed_member_addresses @feat(!DARWIN);
import std::thread;

struct Inner @align(16)
{
	int* ptr;
	int value;
}

struct Outer @packed
{
	char tag;
	Inner inner;
	Inner[2] list;
	int*[<2>] vec;
	uint128 wide;
	char end;
}

union Either
{
	Inner inner;
	uint128 wide;
}

struct WithUnion @packed
{
	char tag;
	Either either;
	String name;
}

int target = 7;
int other = 8;

const uint128 WIDE = 0x0123456789abcdef_fedcba9876543210;

Outer global = { 1, { &target, 2 }, { { &other, 3 }, { &target, 4 } }, { &target, &other }, WIDE, 5 };
tlocal Outer thread_global = { 1, { &target, 2 }, { { &other, 3 }, { &target, 4 } }, { &target, &other }, WIDE, 5 };
WithUnion with_union = { 1, { .inner = { &target, 9 } }, "abc" };
WithUnion with_wide = { 1, { .wide = WIDE }, "abc" };
int** into_packed = (int**)&global.inner.ptr;

enum Kind : (Outer data)
{
	ONE { { 1, { &target, 2 }, { { &other, 3 }, { &target, 4 } }, { &target, &other }, WIDE, 5 } },
	TWO { { .inner.ptr = &other, .end = 6 } },
}

fn bool outer_ok(Outer* o)
{
	return o.tag == 1 && o.inner.ptr == &target && o.inner.value == 2
		&& o.list[0].ptr == &other && o.list[0].value == 3 && o.list[1].ptr == &target && o.list[1].value == 4
		&& o.vec[0] == &target && o.vec[1] == &other && o.wide == WIDE && o.end == 5;
}

fn Outer* local_static()
{
	static Outer o = { 1, { &target, 2 }, { { &other, 3 }, { &target, 4 } }, { &target, &other }, WIDE, 5 };
	return &o;
}

fn Outer* local_thread_static()
{
	tlocal Outer o = { 1, { &target, 2 }, { { &other, 3 }, { &target, 4 } }, { &target, &other }, WIDE, 5 };
	return &o;
}

// The order of constructors must not matter for these.
bool ok_in_init;
fn void at_init() @init(1)
{
	ok_in_init = outer_ok(&global) && outer_ok(local_static()) && outer_ok(&&(Kind.ONE.data));
}

fn void globals() @test
{
	assert(outer_ok(&global));
	assert(with_union.either.inner.ptr == &target && with_union.either.inner.value == 9 && with_union.name == "abc");
	assert(with_wide.either.wide == WIDE);
	assert(mem::load(into_packed, $align: 1) == &target);
}

fn void statics_and_enums() @test
{
	assert(outer_ok(local_static()));
	Kind k = ONE;
	assert(outer_ok(&&k.data));
	k = TWO;
	assert(k.data.inner.ptr == &other && k.data.end == 6 && k.data.wide == 0);
}

fn void locals() @test
{
	Outer o = { 1, { &target, 2 }, { { &other, 3 }, { &target, 4 } }, { &target, &other }, WIDE, 5 };
	assert(outer_ok(&o));
	o.list[1].value++;
	o.wide += 1;
	assert(o.list[1].value == 5 && o.wide == WIDE + 1 && o.list[1].ptr == &target);
}

fn void before_init() @test
{
	assert(ok_in_init);
}

fn void every_thread() @test
{
	assert(outer_ok(&thread_global) && outer_ok(local_thread_static()));
	Thread t;
	t.create(fn int(void* arg) => outer_ok(&thread_global) && outer_ok(local_thread_static()) ? 1 : 0, null)!!;
	assert(t.join()!! == 1);
}

struct Flex
{
	uint128 wide;
	int len;
	char[*] tail;
}

struct WithFlex @packed
{
	char tag;
	Flex flex;
}

WithFlex with_flex = { 1, { .wide = WIDE, .len = 4 } };

fn void flexible_array_in_packed() @test
{
	WithFlex w = with_flex;
	w.flex.len++;
	assert(w.tag == 1 && w.flex.wide == WIDE && w.flex.len == 5 && with_flex.flex.len == 4);
	assert(WithFlex::size == Flex::size + 1);
}
