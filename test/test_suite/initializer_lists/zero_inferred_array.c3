// #opt: --use-stdlib=no
fn void test()
{
    int[*] a = {}; // #error: Zero length
}