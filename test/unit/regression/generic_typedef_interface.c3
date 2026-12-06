module generic_typedef_interface;
import std::io;

struct Boo <Type> { Type x; }

typedef Foo (Printable) <Type> = Boo{Type};

fn sz? Foo.to_format(&self, Formatter* f) @dynamic => f.printf("Foo(%s)", self.x);

fn void generic_typedef_with_interface() @test
{
	Foo{int} a = { 42 };
	Foo{float} b = { 1.5 };
	test::eq(string::tformat("%s|%s", a, b), "Foo(42)|Foo(1.500000)");
}

interface Getter <Type>
{
	fn Type get();
}

struct Box (Getter{int}) { int v; }

fn int Box.get(&self) @dynamic => self.v;

fn void generic_interface() @test
{
	Box b = { 7 };
	Getter{int} g = &b;
	test::eq(g.get(), 7);
}
