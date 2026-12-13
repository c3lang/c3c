// #target: wasm32
module test;

$assert $$POINTER_SIZE == 32;
$assert $$POINTER_SIZE == void*::size * 8;
