// #opt: --use-stdlib=no
int x = 3;

$assert x == 3; // #error: Compile time evaluation requires a compile time constant value.