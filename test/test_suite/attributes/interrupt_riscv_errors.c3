// #opt: --use-stdlib=no
// #target: elf-riscv32
module test;
fn void a(int x) @interrupt {} // #error: may not take any parameters on this target
fn void b() @interrupt("nested") {} // #error: only 'supervisor' is supported on this target
fn void main() @interrupt {} // #error: The main function may not be marked '@interrupt'
