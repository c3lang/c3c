module interface_inherited_inline_impl;
import std;

interface Foo
{
	fn int foo();
}

interface Bar : Foo
{
	fn int bar();
}

struct FooImpl (Foo)
{
	int x;
}

fn int FooImpl.foo(&self) @dynamic => self.x;

struct Baz (Bar)
{
	inline FooImpl foo_impl;
	int y;
}

fn int Baz.bar(&self) @dynamic => self.y;

struct Nested (Bar)
{
	inline Baz baz;
}

fn int Nested.bar(&self) @dynamic => self.y + 100;

struct Override (Bar)
{
	inline FooImpl foo_impl;
}

fn int Override.foo(&self) @dynamic => self.x + 1000;
fn int Override.bar(&self) @dynamic => 3;

fn void inline_member_implements_parent_interface() @test
{
	Baz b = { .x = 1, .y = 2 };
	Bar bar = &b;
	test::eq(bar.foo(), 1);
	test::eq(bar.bar(), 2);
	Foo foo = &b;
	test::eq(foo.foo(), 1);
}

fn void nested_inline_member() @test
{
	Nested n = { .x = 1, .y = 2 };
	Bar bar = &n;
	test::eq(bar.foo(), 1);
	test::eq(bar.bar(), 102);
}

fn void outer_overrides_inline() @test
{
	Override o = { .x = 1 };
	Bar bar = &o;
	test::eq(bar.foo(), 1001);
	test::eq(bar.bar(), 3);
	Foo foo = &o.foo_impl;
	test::eq(foo.foo(), 1);
}
