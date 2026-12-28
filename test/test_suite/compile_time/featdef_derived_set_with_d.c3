// #opt: --use-stdlib=no
// #opt: -D
// #opt: B
module test;
$featdef A;
$featdef B = A; // #error: is a derived feature (declared with '=') and cannot be set with '-D'
