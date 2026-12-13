// #target: linux-x64
// #opt: --x86cpu=avx2-v1
module test;

$assert $$VECTOR_SIZE == 256;
