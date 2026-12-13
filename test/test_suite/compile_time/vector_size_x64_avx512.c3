// #target: linux-x64
// #opt: --x86cpu=avx512
module test;

$assert $$VECTOR_SIZE == 512;
