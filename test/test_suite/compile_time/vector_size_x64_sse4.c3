// #target: linux-x64
// #opt: --x86cpu=sse4
module test;

$assert $$VECTOR_SIZE == 128;
