// #opt: --use-stdlib=no
// #opt: -U
// #opt: B
module test;
$featdef A;
$featdef B = !A; // #error: is a derived feature (declared with '=') and cannot be removed with '-U'
