// #opt: --use-stdlib=no
// #opt: --strip-unused=no
fn void test()
{
    int i = 0;
    defer
    {
        i = i + 1;
    }
    return;
}