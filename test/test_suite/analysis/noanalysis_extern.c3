module test;

extern fn void foo() @noanalysis; // #error: '@noanalysis' cannot be used on extern functions
extern fn void bar();
