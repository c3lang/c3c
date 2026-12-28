// #opt: --use-stdlib=no
// #opt: --strip-unused=no
module for_test;



fn int test1()
{
    for (int x = 0;;)
    {
    }
}

fn int test2()
{
    for (int x = 0; 1 ;)
    {
    }
}

fn int test3()
{
    for (; 1 ;2)
    {
    }
}
