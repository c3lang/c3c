// #opt: --use-stdlib=no
// #opt: --strip-unused=no
struct Foo { int a; }

fn void test4()
{
    int x = (int)(32);
}

fn void test5()
{
    Foo x = (Foo)((Foo){32});
}