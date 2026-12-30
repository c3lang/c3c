// #opt: --use-stdlib=no
module test;

fn bool a() => $feat(-MACOS); // #error: One or more feature names were expected here
fn bool b() => $feat(~WIN32); // #error: One or more feature names were expected here
fn bool c() => $feat(MACOS & *WIN32); // #error: One or more feature names were expected here
