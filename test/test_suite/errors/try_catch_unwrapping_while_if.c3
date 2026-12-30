// #opt: --use-stdlib=no
extern fn int printf(char* fmt, ...);

extern fn int? err();
excuse X;

fn void test1()
{
    int? z = 234;
    if (try z)
    {
        int y = z;
        z = 12;
        z = X~; // #error: 'z' has been unwrapped, so it has type 'int' here and can't be assigned an optional
    }
}


fn void test4()
{
    int? z = 234;
    int? w = 123;
    if (try z && try w && 1)
    {
        int y = z;
        y = w;
    }
}

fn void test5()
{
    int? z = 234;
    int? w = 123;
    if (try z && try w)
    {
        int y = z;
    }
}
fn void test5b()
{
    int? z = 234;
    int? w = 123;
    if (try z && try z) // #error: This variable is already unwrapped, so you cannot use 'try' on it again, please remove the 'try'.
    {
        int y = z;
    }
}

fn void test6()
{
    int? z = 234;
    int? w = 123;
    while (try z)
    {
        int y = z;
        break;
    }
}

fn void test7()
{
    int? z = 234;
    int? w = 123;
    if (catch z)
    {
    }
    else
    {
        int y = z;
    }
}

fn void test8()
{
    int? z = 234;
    int? w = 123;
    if (catch z)
    {
    }
    else
    {
        int y = z;
    }
}
fn void test9()
{
    int? z = 234;
    int? w = 123;
    if (catch e = z)
    {
    }
    else
    {
        int y = z;
    }
}

fn void test10()
{
    int? z = 234;
    if (catch e = z) return;
    if (catch e = z) return; // #error: 'z' is already unwrapped, so you cannot use 'catch' on it again
}
