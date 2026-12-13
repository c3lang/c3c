// #target: linux-x64
module test;

$assert $$POINTER_SIZE == 64;
$assert $$POINTER_SIZE == void*::size * 8;
