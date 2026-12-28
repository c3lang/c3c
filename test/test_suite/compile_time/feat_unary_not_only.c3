// #opt: --use-stdlib=no
module test;

fn void a() @feat(-MACOS) {} // #error: One or more feature names were expected here
fn void b() @feat(~MACOS) {} // #error: One or more feature names were expected here
fn void c() @feat(*MACOS) {} // #error: One or more feature names were expected here
fn void d() @feat(+MACOS) {} // #error: One or more feature names were expected here
fn void e() @feat(&&MACOS) {} // #error: One or more feature names were expected here
fn void f() @feat(WIN32 | -MACOS) {} // #error: One or more feature names were expected here
fn void g() @feat(!-MACOS) {} // #error: One or more feature names were expected here
fn void h() @feat(&MACOS) {} // #error: One or more feature names were expected here
fn void i() @feat(++MACOS) {} // #error: One or more feature names were expected here
fn void j() @feat(--MACOS) {} // #error: One or more feature names were expected here
fn void k() @feat(WIN32 | &MACOS) {} // #error: One or more feature names were expected here
