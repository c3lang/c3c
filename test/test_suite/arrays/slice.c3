// #opt: --use-stdlib=no
// #opt: --strip-unused=no
fn void test()
{
    int[3] x = { 1, 2, 3 };
    int[] z = &x;
    z[1];
//    z.size();
}