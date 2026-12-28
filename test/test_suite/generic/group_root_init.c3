// #opt: --use-stdlib=no
module test;
struct Foo <Type> { Type a; }
fn void a() <Type> @init {} // #error: A function with '@init' cannot create a generic group
fn void b() <Type> @init(10) {} // #error: A function with '@init' cannot create a generic group
fn void c() <Type> @finalizer {} // #error: A function with '@finalizer' cannot create a generic group
fn void d() <Type> @test {} // #error: A function with '@test' cannot create a generic group
fn void e() <Type> @benchmark {} // #error: A function with '@benchmark' cannot create a generic group
fn void f() <Type> @private @init {} // #error: A function with '@init' cannot create a generic group
