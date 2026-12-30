// #opt: --use-stdlib=no
// #opt: --strip-unused=no

int z;

excuse FOO;

fn void test(int a = z) {}

fn void test2(int b = FOO~) {}