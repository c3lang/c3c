// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
struct Foo <Type> { Type a; }
fn void a() <.Foo> @init {}
fn void b() <.Foo> @finalizer {}
fn void c() <.Foo> @test {}
fn void d() <.Foo> @benchmark {}

module foo <Type>;
struct Bar { Type a; }
fn void e() @init {}

module foo <.Bar>;
fn void f() @finalizer {}

module foo <.Bar> @test;
fn void g() {}

module test;
import foo;
fn void main()
{
	Foo{int} x;
	Bar{int} y;
}
