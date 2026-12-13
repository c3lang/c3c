// #target: linux-riscv64
// #opt: --riscv-cpu=rvgcv
module test;

$assert $$VECTOR_SIZE == 128;
