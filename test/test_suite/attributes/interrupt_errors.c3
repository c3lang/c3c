// #opt: --use-stdlib=no
// #target: elf-x64
module test;
struct Frame
{
	ulong ip, cs, flags, sp, ss;
}
fn int a(Frame* f) @interrupt => 1; // #error: may only return 'void'
fn void b() @interrupt {} // #error: must take a pointer to the interrupt frame
fn void c(Frame f) @interrupt {} // #error: must be a pointer to the interrupt frame
fn void d(Frame* f, uint x) @interrupt {} // #error: must have the type 'ulong'
fn void e(Frame* f, ulong x, ulong y) @interrupt {} // #error: must take a pointer to the interrupt frame
fn void f(Frame* f, ...) @interrupt {} // #error: may not be variadic
fn void g(Frame* f) @interrupt @naked {} // #error: may not be combined with '@naked'
fn void Frame.h(&self) @interrupt {} // #error: Methods may not be marked '@interrupt'
fn void i(Frame* f) @interrupt("supervisor") {} // #error: does not take an argument on this target
fn void? j(Frame* f) @interrupt {} // #error: may only return 'void'
fn void k() @interrupt @init {} // #error: may not be combined with '@test'
