// #opt: --use-stdlib=no
module test;
$featdef FOO
fn void test() {} // #error: Expected ';'
