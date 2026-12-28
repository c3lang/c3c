// #opt: --use-stdlib=no
// #target: elf-aarch64
module test;
fn void a() @interrupt {} // #error: '@interrupt' is not supported on this target
