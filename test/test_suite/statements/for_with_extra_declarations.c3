// #opt: --use-stdlib=no
// #opt: --strip-unused=no
fn void test()
{
    int j;
    for (int i = 0; i < 10; i++)
    {

    }
    for (int i = 0, int foo = 0; i < 10; i++)
    {

    }

    for (int i = 0, j = 1; i < 10; i++, j++)
    {

    }
}