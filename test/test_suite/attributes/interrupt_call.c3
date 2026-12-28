// #opt: --use-stdlib=no
// #target: elf-x64
module test;
fn void handler(void* f) @interrupt {}
macro call(f) => handler(f); // #error: may not be directly called
fn void a(void* f) { handler(f); } // #error: may not be directly called
fn void b(void* f) { call(f); }
const HANDLER = &handler;
fn void c(void* f) { (&handler)(f); } // #error: may not be directly called
fn void d(void* f) { HANDLER(f); } // #error: may not be directly called
fn void e(void* f) { var $k = &handler; $k(f); } // #error: may not be directly called
fn void g(void* f) { (fn void(void* x) @interrupt {})(f); } // #error: may not be directly called
